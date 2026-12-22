// <ellie-code-editor>: CodeMirror 5, carried over from Ellie.
//   properties in:  editorValue, mode ("elm" | "htmlmixed"), linterMessages,
//                   fontSize (px), vimMode, lineWrapping, languageServer,
//                   readOnly, jump ({ line, column, id } | null: 1-based; a
//                   new id moves the cursor there and scrolls it into view)
//   events out:     change (read target.editorValue)
//                   symbol (detail: { signature, link } | null), the name at
//                   the cursor, when languageServer is on
//
// With languageServer on (Main.elm), the editor feeds its text to
// elm-language-server, shows a hover card for the name under the mouse, and
// completes names as you type (Ctrl-Space to ask).
// CodeMirror loads as its own chunk; elements rendered before it arrives
// upgrade once the element is defined.
const load = () => import("./CodeEditor/CodeMirror.js").then(({ default: CodeMirror }) => CodeMirror);
const loadLanguageServer = () =>
  Promise.all([import("../LanguageServer.js"), import("./CodeEditor/Hover.js"), import("./CodeEditor/Autocomplete.js")]);

const start = (_app) =>
  load().then((CodeMirror) => {
    CodeMirror.registerHelper("lint", "elm", (_text, _options, instance) => instance._errors || []);

    customElements.define(
      "ellie-code-editor",
      class extends HTMLElement {
        constructor() {
          super();
          this._instance = null;
          // Elm may have set properties before the element was defined.
          this._value = this.takeProperty("editorValue") ?? "";
          this._mode = this.takeProperty("mode") ?? "htmlmixed";
          this._errors = this.takeProperty("linterMessages") ?? [];
          this._fontSize = this.takeProperty("fontSize") ?? 14;
          this._vimMode = this.takeProperty("vimMode") ?? false;
          this._lineWrapping = this.takeProperty("lineWrapping") ?? false;
          this._languageServer = this.takeProperty("languageServer") ?? false;
          this._readOnly = this.takeProperty("readOnly") ?? false;
          this._jump = this.takeProperty("jump") ?? null;
          this._jumped = null;
          this._symbol = null;
          // CodeMirror only measures itself on window resize; split panes and
          // the stacked mobile sections resize it without one.
          this._resizeObserver = new ResizeObserver(() => this._instance?.refresh());
        }

        takeProperty(name) {
          if (!Object.prototype.hasOwnProperty.call(this, name)) return undefined;
          const value = this[name];
          delete this[name];
          return value;
        }

        get editorValue() {
          return this._value;
        }

        set editorValue(value) {
          if (value === null || value === this._value) return;
          const before = this._value;
          this._value = value;
          if (!this._instance) return;
          // A new value from outside (formatting) keeps the view and the cursor
          // where they were, as near as the new text allows. A `module` line
          // added on top moves the cursor down with the rest.
          const { left, top } = this._instance.getScrollInfo();
          const { line, ch } = this._instance.getCursor();
          const added = value.endsWith(before) ? value.slice(0, value.length - before.length).split("\n").length - 1 : 0;
          this._instance.setValue(value);
          this._instance.setCursor({ line: line + added, ch });
          this._instance.scrollTo(left, top);
        }

        get mode() {
          return this._mode;
        }

        set mode(value) {
          if (value === this._mode) return;
          this._mode = value;
          this._instance?.setOption("mode", value);
        }

        get linterMessages() {
          return this._errors;
        }

        set linterMessages(value) {
          this._errors = value ?? [];
          if (!this._instance) return;
          this._instance._errors = this._errors;
          this._instance.performLint();
        }

        get fontSize() {
          return this._fontSize;
        }

        set fontSize(value) {
          if (value === this._fontSize) return;
          this._fontSize = value;
          this.style.setProperty("--editor-font-size", `${value}px`);
          this._instance?.refresh();
        }

        get vimMode() {
          return this._vimMode;
        }

        set vimMode(value) {
          if (value === this._vimMode) return;
          this._vimMode = value;
          this._instance?.setOption("keyMap", value ? "vim" : "default");
        }

        get lineWrapping() {
          return this._lineWrapping;
        }

        set lineWrapping(value) {
          if (value === this._lineWrapping) return;
          this._lineWrapping = value;
          this._instance?.setOption("lineWrapping", value);
        }

        get readOnly() {
          return this._readOnly;
        }

        set readOnly(value) {
          if (value === this._readOnly) return;
          this._readOnly = value;
          this._instance?.setOption("readOnly", value);
        }

        get jump() {
          return this._jump;
        }

        set jump(value) {
          this._jump = value;
          this.applyJump();
        }

        applyJump() {
          const jump = this._jump;
          if (!jump || !this._instance || jump.id === this._jumped) return;
          this._jumped = jump.id;
          const cm = this._instance;
          // A newly shown editor has to measure itself before it can scroll.
          requestAnimationFrame(() => {
            cm.refresh();
            cm.focus();
            cm.setCursor({ line: jump.line - 1, ch: jump.column - 1 });
            cm.scrollIntoView(null, cm.getScrollInfo().clientHeight / 3);
          });
        }

        get languageServer() {
          return this._languageServer;
        }

        set languageServer(value) {
          if (value === this._languageServer) return;
          this._languageServer = value;
          if (value && this._instance) this.startLanguageServer();
        }

        // Once per element; the server itself outlives it.
        startLanguageServer() {
          if (this._languageServerStarted) return;
          this._languageServerStarted = true;
          const cm = this._instance;
          loadLanguageServer().then(([languageServer, { attachHover }, { attachAutocomplete }]) => {
            languageServer.setSource(this._value);
            cm.on("changes", () => languageServer.setSource(this._value));
            attachAutocomplete(cm, { CodeMirror, complete: languageServer.complete });
            if (window.matchMedia("(pointer: fine)").matches) {
              attachHover(cm, { CodeMirror, describe: languageServer.describe });
            }
            let timer = null;
            let request = 0;
            cm.on("cursorActivity", () => {
              clearTimeout(timer);
              timer = setTimeout(async () => {
                const mine = ++request;
                const { line, ch } = cm.getCursor();
                const symbol = await languageServer.describe(line, ch);
                if (mine !== request) return;
                const detail = symbol && { signature: symbol.signature, link: symbol.link };
                if (JSON.stringify(detail) === JSON.stringify(this._symbol)) return;
                this._symbol = detail;
                this.dispatchEvent(new CustomEvent("symbol", { detail }));
              }, 150);
            });
          });
        }

        connectedCallback() {
          // Not in the constructor: document.createElement rejects elements
          // whose constructor adds attributes, style included.
          this.style.setProperty("--editor-font-size", `${this._fontSize}px`);
          if (!this._instance) this.createInstance();
          this._resizeObserver.observe(this);
        }

        disconnectedCallback() {
          this._resizeObserver.disconnect();
        }

        // CodeMirror scrolls sideways itself on a wheel event, but when the
        // editor can't scroll vertically and the gesture has any vertical
        // movement it leaves the event alone (codemirror5 #3579). The browser
        // then scrolls a second time, natively, and the fixed gutter lags a
        // frame behind it. When CodeMirror has already scrolled, cancel the
        // native scroll.
        preventDoubleHorizontalScroll(scroller) {
          let scrollLeft = 0;
          this.addEventListener("wheel", () => (scrollLeft = scroller.scrollLeft), { capture: true });
          this.addEventListener(
            "wheel",
            (event) => {
              if (event.deltaX !== 0 && scroller.scrollLeft !== scrollLeft) event.preventDefault();
            },
            { passive: false },
          );
        }

        createInstance() {
          // On touch screens the browser scrolls ahead of the page's scripts,
          // and CodeMirror keeps line numbers in place from a scroll handler,
          // so they trail behind and wobble. There they scroll with the code,
          // and more lines are drawn ahead so fewer appear mid-scroll.
          const touch = window.matchMedia("(pointer: coarse)").matches;
          this._instance = CodeMirror(this, {
            value: this._value,
            mode: this._mode,
            screenReaderLabel: this._mode === "elm" ? "Elm" : "HTML",
            theme: "catppuccin",
            keyMap: this._vimMode ? "vim" : "default",
            lineWrapping: this._lineWrapping,
            readOnly: this._readOnly,
            lineNumbers: true,
            fixedGutter: !touch,
            viewportMargin: touch ? 50 : 10,
            styleActiveLine: { nonEmpty: true },
            smartIndent: true,
            indentWithTabs: false,
            indentUnit: 4,
            tabSize: 4,
            lint: { lintOnChange: false },
            dragDrop: false,
            extraKeys: {
              Tab(cm) {
                cm.replaceSelection(" ".repeat(cm.getOption("indentUnit")));
              },
            },
          });
          this._instance._errors = this._errors;
          this._instance.performLint();
          this.preventDoubleHorizontalScroll(this._instance.getScrollerElement());
          // Fires once per batch of edits, so Elm always holds the current text.
          this._instance.on("changes", () => {
            this._value = this._instance.getValue();
            this.dispatchEvent(new Event("change"));
          });
          if (this._languageServer) this.startLanguageServer();
          this.applyJump();
        }
      },
    );
  });

export default { start };
