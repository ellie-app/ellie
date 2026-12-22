// <ellie-output>: runs a compiled program in a sandboxed iframe.
//   properties in:  html (the user's page), elmSource (compiled JS),
//                   showDebugger (the Elm debugger in place of the program)
//   events out:     log (detail { label, body }), runtimeException (detail message),
//                   canDebug (the program has a debugger; fires once per run)
// `start` takes onStarting, called before each run, and onStarted, called once
// the program is up. An endless loop in it freezes the page in between.
//
// The iframe gets `sandbox` without allow-same-origin, so user code runs in an
// opaque origin and cannot reach the editor's storage or DOM. The document is
// built inline as srcdoc: the compiled JS goes into <head> before the user's
// scripts, so `Elm.Main.init` in the page body finds it.

// What the program has in its storage (see embeddedApi), for its next run.
const storage = { localStorage: {}, sessionStorage: {} };

// Runs inside the iframe before the program. `start` is what the parent has as
// the page loads: { showDebugger, theme, storage }. Messages follow later
// changes.
const embeddedApi = (start) => `(function (start) {
  var parent = window.parent

  var log = console.log
  console.log = function () {
    var first = arguments[0]
    if (arguments.length === 1 && typeof first === 'string' && first.indexOf(': ') !== -1) {
      var split = first.split(': ')
      parent.postMessage({ tag: 'Log', label: split[0], body: split.slice(1).join(': ') }, '*')
    }
    log.apply(this, arguments)
  }

  window.addEventListener('error', function (e) {
    parent.postMessage({ tag: 'RuntimeException', message: e.message }, '*')
  })

  document.addEventListener('DOMContentLoaded', function () {
    parent.postMessage({ tag: 'Started' }, '*')
  })

  // A sandboxed page has no storage: just reading window.localStorage throws.
  // These stand in for it. The parent keeps their items while Ellie is open.
  Object.keys(start.storage).forEach(function (name) {
    var items = Object.create({
      getItem: function (key) { return Object.hasOwn(items, key) ? items[key] : null },
      setItem: function (key, value) { storage[key] = value },
      removeItem: function (key) { delete storage[key] },
      clear: function () { Object.keys(items).forEach(storage.removeItem) },
      key: function (index) { return Object.keys(items)[index] ?? null },
      get length() { return Object.keys(items).length }
    })
    Object.assign(items, start.storage[name])
    function keep() {
      parent.postMessage({ tag: 'Storage', name: name, items: items }, '*')
      return true
    }
    // Items are properties too: localStorage.todos = '[]'
    var storage = new Proxy(items, {
      set: function (_, key, value) { items[key] = String(value); return keep() },
      deleteProperty: function (_, key) { delete items[key]; return keep() }
    })
    Object.defineProperty(window, name, { value: storage })
  })

  // The debugger closes its popup when the page unloads. Here the popup is
  // part of this document, and sandboxed frames may not listen for unload at
  // all (Chrome logs a permissions policy violation), so those listeners are
  // dropped.
  var addEventListener = window.addEventListener
  window.addEventListener = function (type) {
    if (type === 'unload') return
    return addEventListener.apply(this, arguments)
  }

  // DEBUGGER
  // Programs compiled with --debug show a button that opens the debugger in a
  // popup window. The parent hides the button and switches between program and
  // debugger itself (ShowProgram / ShowDebugger). The sandbox gives a nested
  // iframe its own opaque origin, so instead of a popup window the debugger
  // renders into a full-page shadow root in this document, through a stand-in
  // for the popup's window and document.
  var buttonSelector = 'div[style*="z-index: 2147483647"][style*="background-color: rgb(18, 147, 216)"]'
  var hideButton = document.createElement('style')
  hideButton.textContent = buttonSelector + ' { display: none !important; }'
  document.head.appendChild(hideButton)

  var popout = null
  var wantDebugger = start.showDebugger
  // The debugger starts side by side; stacked (its "Swap Layout") fits the
  // output pane better. It keeps its layout for the whole run, so this swaps
  // once, the first time it renders, and the button still swaps back.
  var layoutSwapped = false
  function swapLayoutOnce(root) {
    var swapper = new MutationObserver(function () {
      var button = Array.prototype.find.call(root.querySelectorAll('button'), function (b) {
        return b.textContent === 'Swap Layout'
      })
      if (!button) return
      swapper.disconnect()
      layoutSwapped = true
      button.click()
    })
    swapper.observe(root, { childList: true, subtree: true })
  }

  // THEME
  // The parent sends Ellie's palette ({ scheme, colors: { base, text, ... } });
  // it becomes --ctp-* properties on the debugger's host and the page root, and
  // these rules repaint the debugger's inline colors with them.
  var theme = start.theme
  var debuggerStyles = [
    'body { background: var(--ctp-base) !important; color: var(--ctp-text) !important; }',
    // history sidebar, and the bars above and below it
    '[style*="background-color: rgb(61, 61, 61)"] { background-color: var(--ctp-mantle) !important; color: var(--ctp-subtext1) !important; }',
    '[style*="background-color: rgb(50, 50, 50)"] { background-color: var(--ctp-crust) !important; }',
    'button[style*="rgb(18, 147, 216)"] { background: var(--ctp-mauve) !important; color: var(--ctp-base) !important; }',
    'input[type="range"] { accent-color: var(--ctp-mauve); }',
    '.elm-debugger-entry:hover { background-color: var(--ctp-surface0) !important; }',
    '.elm-debugger-entry-selected, .elm-debugger-entry-selected:hover { background-color: var(--ctp-surface1) !important; color: var(--ctp-text); }',
    '.elm-debugger-entry-index { color: var(--ctp-overlay0) !important; }',
    // message and model: section labels, arrows, strings, numbers, keys
    '[style*="color: rgb(204, 204, 204)"] { color: var(--ctp-overlay1) !important; }',
    '[style*="color: rgb(119, 119, 119)"] { color: var(--ctp-overlay1) !important; }',
    '[style*="color: rgb(196, 26, 22)"] { color: var(--ctp-green) !important; }',
    '[style*="color: rgb(28, 0, 207)"] { color: var(--ctp-peach) !important; }',
    '[style*="color: rgb(136, 19, 145)"] { color: var(--ctp-lavender) !important; }'
  ].join(' ')
  // "Click to Resume" covers the program while the debugger is paused.
  var overlayStyle = document.createElement('style')
  overlayStyle.textContent = '#elm-debugger-overlay[style*="rgba(200, 200, 200, 0.7)"], #elm-debugger-overlay [style*="rgba(200, 200, 200, 0.7)"] { background-color: color-mix(in srgb, var(--ctp-crust, rgb(200, 200, 200)) 80%, transparent) !important; color: var(--ctp-text, white) !important; }'
  document.head.appendChild(overlayStyle)

  // Only the debugger's host gets the color scheme: on the page root it would
  // repaint the program's default background and text.
  function applyTheme(element, withScheme) {
    if (withScheme) element.style.colorScheme = theme.scheme
    Object.keys(theme.colors).forEach(function (name) {
      element.style.setProperty('--ctp-' + name, theme.colors[name])
    })
  }

  window.open = function () {
    var host = document.createElement('div')
    host.style.cssText = 'position:fixed;inset:0;z-index:2147483647;background:var(--ctp-base);color:var(--ctp-text)'
    applyTheme(host, true)
    var root = host.attachShadow({ mode: 'open' })
    root.appendChild(document.createElement('body'))
    if (!layoutSwapped) swapLayoutOnce(root)
    // After the body: doc.body below is the root's first element.
    var style = document.createElement('style')
    style.textContent = debuggerStyles
    root.appendChild(style)
    // While the program is paused, the debugger blocks input with capture
    // listeners on document, letting through only events from under
    // #elm-debugger-overlay (wheel and scroll: #elm-debugger-details). Its own
    // window would never be blocked, but here, seen from document, its events
    // come from the host, so the host sits under both ids.
    var passOverlay = document.createElement('div')
    passOverlay.id = 'elm-debugger-overlay'
    passOverlay.style.display = 'contents'
    var passDetails = document.createElement('div')
    passDetails.id = 'elm-debugger-details'
    passDetails.style.display = 'contents'
    passDetails.appendChild(host)
    passOverlay.appendChild(passDetails)
    document.documentElement.appendChild(passOverlay)

    var onUnload = function () {}
    var keydowns = []
    var doc = {
      nodeType: 9,
      title: '',
      // The debugger replaces the placeholder body with its own on first render.
      get body() { return root.firstElementChild },
      createElement: function (tag) { return document.createElement(tag) },
      createElementNS: function (ns, tag) { return document.createElementNS(ns, tag) },
      createTextNode: function (text) { return document.createTextNode(text) },
      createDocumentFragment: function () { return document.createDocumentFragment() },
      getElementById: function (id) { return root.getElementById(id) },
      addEventListener: function (type, fn) {
        if (type !== 'keydown') return
        keydowns.push(fn)
        // Capture on window runs before the blocker on document.
        window.addEventListener('keydown', fn, true)
      }
    }
    popout = {
      host: host,
      document: doc,
      close: function () {
        if (popout !== this) return
        popout = null
        keydowns.forEach(function (fn) { window.removeEventListener('keydown', fn, true) })
        passOverlay.remove()
        onUnload()
      },
      addEventListener: function (type, fn) { if (type === 'unload') onUnload = fn }
    }
    return popout
  }

  function openDebugger() {
    var button = document.querySelector(buttonSelector)
    if (button) button.click()
    return !!button
  }

  window.addEventListener('message', function (event) {
    if (event.source !== parent) return
    if (event.data.tag === 'ShowDebugger') {
      wantDebugger = true
      if (!popout) openDebugger()
    } else if (event.data.tag === 'Theme') {
      theme = event.data
      applyTheme(document.documentElement, false)
      if (popout) applyTheme(popout.host, true)
    } else if (event.data.tag === 'ShowProgram') {
      wantDebugger = false
      if (popout) popout.close()
    }
  })

  // The button appears once the program starts. Open the debugger if the parent
  // wants it, before the program is ever painted, then say it's available.
  var watcher = new MutationObserver(function () {
    if (!document.querySelector(buttonSelector)) return
    watcher.disconnect()
    if (wantDebugger && !popout) openDebugger()
    parent.postMessage({ tag: 'CanDebug' }, '*')
  })
  watcher.observe(document.documentElement, { childList: true, subtree: true })
}(${JSON.stringify(start)}))`;

// Inline script text must not end the <script> element early.
const scriptText = (js) => js.replace(/<\/script/gi, "<\\/script").replace(/<!--/g, "<\\!--");

// The `type`s of an ordinary script, not a module or data.
const SCRIPT_TYPES = ["", "text/javascript", "application/javascript"];

const buildDocument = (html, elmSource, start) => {
  const doc = new DOMParser().parseFromString(html, "text/html");
  // The page's own scripts run last, as they always have in Ellie, so they can
  // use a library that loads below them. Browsers only defer a script with a
  // `src`, so each becomes a data: URL. `crossorigin` lets the page read its
  // errors.
  for (const script of [...doc.scripts]) {
    if (script.hasAttribute("src") || !SCRIPT_TYPES.includes(script.type.trim().toLowerCase())) continue;
    script.src = `data:text/javascript;charset=utf-8,${encodeURIComponent(script.textContent)}`;
    script.defer = true;
    // Without a `src` it did nothing. Now it would beat `defer`.
    script.async = false;
    script.crossOrigin = "";
    script.textContent = "";
    doc.body.append(script);
  }
  const scripts = [embeddedApi(start), elmSource].map((js) => {
    const script = doc.createElement("script");
    script.textContent = scriptText(js);
    return script;
  });
  doc.head.prepend(...scripts);
  const charset = doc.createElement("meta");
  charset.setAttribute("charset", "utf-8");
  doc.head.prepend(charset);
  return "<!DOCTYPE html>" + doc.documentElement.outerHTML;
};

// The Catppuccin colors the debugger is repainted with.
const THEME_COLORS = [
  "base", "mantle", "crust", "surface0", "surface1", "overlay0", "overlay1",
  "text", "subtext1", "mauve", "lavender", "green", "peach",
];

const start = (_app, { onStarting, onStarted } = {}) =>
  customElements.define(
    "ellie-output",
    class extends HTMLElement {
      constructor() {
        super();
        this._html = this.takeProperty("html") ?? "";
        this._elmSource = this.takeProperty("elmSource") ?? null;
        this._showDebugger = this.takeProperty("showDebugger") ?? false;
        this._frame = null;
        this._scheduled = false;
        this._onMessage = this._onMessage.bind(this);
        // Theme.js switches flavors with a class on <html>.
        this._themeObserver = new MutationObserver(() => this._postTheme());
      }

      takeProperty(name) {
        if (!Object.prototype.hasOwnProperty.call(this, name)) return undefined;
        const value = this[name];
        delete this[name];
        return value;
      }

      get html() {
        return this._html;
      }

      set html(value) {
        if (value === this._html) return;
        this._html = value;
        this._render();
      }

      get elmSource() {
        return this._elmSource;
      }

      set elmSource(value) {
        if (value === this._elmSource) return;
        this._elmSource = value;
        this._render();
      }

      get showDebugger() {
        return this._showDebugger;
      }

      set showDebugger(value) {
        if (value === this._showDebugger) return;
        this._showDebugger = value;
        this._postMode();
      }

      _postMode() {
        this._frame?.contentWindow?.postMessage({ tag: this._showDebugger ? "ShowDebugger" : "ShowProgram" }, "*");
      }

      _postTheme() {
        this._frame?.contentWindow?.postMessage({ tag: "Theme", ...this._theme() }, "*");
      }

      // The frame can't read this page's CSS, so it's told the palette.
      _theme() {
        const root = getComputedStyle(document.documentElement);
        const colors = Object.fromEntries(
          THEME_COLORS.map((name) => [name, root.getPropertyValue(`--catppuccin-color-${name}`).trim()]),
        );
        return { scheme: root.colorScheme, colors };
      }

      connectedCallback() {
        this._frame = document.createElement("iframe");
        this._frame.title = "Program";
        this._frame.setAttribute("sandbox", "allow-scripts allow-forms allow-modals allow-popups");
        this._frame.style.cssText = "display:block;width:100%;height:100%;border:0;background:#fff";
        this.appendChild(this._frame);
        window.addEventListener("message", this._onMessage);
        this._themeObserver.observe(document.documentElement, { attributes: true, attributeFilter: ["class"] });
        this._render();
      }

      disconnectedCallback() {
        window.removeEventListener("message", this._onMessage);
        this._themeObserver.disconnect();
        this._frame.remove();
        this._frame = null;
      }

      // html and elmSource usually change together; build the page once.
      _render() {
        if (!this._frame || this._scheduled) return;
        this._scheduled = true;
        requestAnimationFrame(() => {
          this._scheduled = false;
          if (!this._frame || this._elmSource === null) return;
          onStarting?.();
          this._frame.srcdoc = buildDocument(this._html, this._elmSource, {
            showDebugger: this._showDebugger,
            theme: this._theme(),
            storage,
          });
        });
      }

      _onMessage(event) {
        if (!this._frame || event.source !== this._frame.contentWindow) return;
        const { data } = event;
        if (data.tag === "Started") {
          onStarted?.();
        } else if (data.tag === "Storage") {
          storage[data.name] = data.items;
        } else if (data.tag === "Log") {
          this.dispatchEvent(new CustomEvent("log", { detail: { label: data.label, body: data.body } }));
        } else if (data.tag === "RuntimeException") {
          this.dispatchEvent(new CustomEvent("runtimeException", { detail: data.message }));
        } else if (data.tag === "CanDebug") {
          this.dispatchEvent(new CustomEvent("canDebug"));
          // Either may have changed while the page loaded, before it listened.
          this._postTheme();
          this._postMode();
        }
      }
    },
  );

export default { start };
