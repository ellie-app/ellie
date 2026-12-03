export default {
  start(app) {
    import("./Icon.svg?raw").then(({ default: text }) => {
      customElements.define(
        "ellie-ui-icon-sprite",
        class extends HTMLElement {
          connectedCallback() {
            this.style.display = "none";
            this.innerHTML = text;
          }
        }
      );
    });
  }
};
