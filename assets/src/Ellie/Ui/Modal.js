// <ellie-ui-modal>, borrowed from super's Super/Ui/Modal.js.
//   properties in:  initialFocus (selector), else the first focusable element
//   events out:     close-modal, on Escape or a click on [data-overlay]
// Focus stays inside the dialog while it is mounted.
import { createFocusTrap } from "focus-trap";

export default {
  start: (_app) =>
    customElements.define(
      "ellie-ui-modal",
      class extends HTMLElement {
        constructor() {
          super();
          this._focusTrap = null;
          this._closeModal = this._closeModal.bind(this);
          this._onKeyDown = this._onKeyDown.bind(this);
        }

        connectedCallback() {
          this.querySelector("[data-overlay]").addEventListener("click", this._closeModal);
          window.addEventListener("keydown", this._onKeyDown);
          this._focusTrap = createFocusTrap(this, {
            // Another dialog can take this one's place. The trap sees the focused
            // element go and asks again; Elm clears the property with "".
            initialFocus: () => this.initialFocus || undefined,
            escapeDeactivates: false,
            clickOutsideDeactivates: false,
            fallbackFocus: this,
            allowOutsideClick: true,
          });
          this._focusTrap.activate();
        }

        disconnectedCallback() {
          this._focusTrap?.deactivate();
          window.removeEventListener("keydown", this._onKeyDown);
        }

        _onKeyDown(event) {
          if (event.key === "Escape") this._closeModal();
        }

        _closeModal() {
          this.dispatchEvent(new CustomEvent("close-modal"));
        }
      },
    ),
};
