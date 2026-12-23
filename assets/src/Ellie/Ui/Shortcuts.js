// <ellie-shortcuts>: keyboard shortcuts for the whole page.
//   properties in:  shortcuts ([{ code, command, shift, alt }]; command is
//                   ⌘ or Ctrl)
//   events out:     shortcut (detail.index into shortcuts)
// Listens on window in the capture phase, so a match is handled before
// CodeMirror types it or the browser runs its own shortcut (⌘K, ⌘,).
export default {
  start: (_app) =>
    customElements.define(
      "ellie-shortcuts",
      class extends HTMLElement {
        constructor() {
          super();
          this.shortcuts = this.takeProperty("shortcuts") ?? [];
          this._onKeyDown = this._onKeyDown.bind(this);
        }

        takeProperty(name) {
          if (!Object.prototype.hasOwnProperty.call(this, name)) return undefined;
          const value = this[name];
          delete this[name];
          return value;
        }

        connectedCallback() {
          window.addEventListener("keydown", this._onKeyDown, true);
        }

        disconnectedCallback() {
          window.removeEventListener("keydown", this._onKeyDown, true);
        }

        _onKeyDown(event) {
          const command = event.metaKey || event.ctrlKey;
          const index = this.shortcuts.findIndex(
            (shortcut) =>
              shortcut.code === event.code &&
              shortcut.command === command &&
              shortcut.shift === event.shiftKey &&
              shortcut.alt === event.altKey,
          );
          if (index === -1) return;
          event.preventDefault();
          event.stopPropagation();
          this.dispatchEvent(new CustomEvent("shortcut", { detail: { index } }));
        }
      },
    ),
};
