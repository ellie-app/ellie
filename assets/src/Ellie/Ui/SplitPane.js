// <ellie-split-pane>: two panels and a draggable divider, carried over from
// Ellie. Children must be [panel, divider, panel]; the divider keeps its own
// size and the panels share the rest. Drags with mouse, pen or touch.
//   properties in:  isVertical, ratio (divider position, 0–1), originalRatio,
//                   firstMinSize, secondMinSize (px each panel keeps),
//                   collapsed ("first" | "second" | null: that panel shrinks
//                   to its min size and the divider narrows away)
//   events out:     resize (read target.ratio) after a drag or a double-click reset
const throttleToFrame = (fn) => {
  let scheduled = false;
  let args = null;
  return (...next) => {
    args = next;
    if (scheduled) return;
    scheduled = true;
    requestAnimationFrame(() => {
      scheduled = false;
      fn(...args);
    });
  };
};

const start = (_app) =>
  customElements.define(
    "ellie-split-pane",
    class extends HTMLElement {
      constructor() {
        super();
        this._isVertical = this.takeProperty("isVertical") ?? false;
        this._ratio = this.takeProperty("ratio") ?? 0.5;
        this._originalRatio = this.takeProperty("originalRatio") ?? 0.5;
        this._firstMinSize = this.takeProperty("firstMinSize") ?? 0;
        this._secondMinSize = this.takeProperty("secondMinSize") ?? 0;
        this._collapsed = this.takeProperty("collapsed") ?? null;
        // The divider's own size from its classes, measured once.
        this._dividerSize = null;
        this._transitionTimer = null;
        this.onDividerPointerMove = this.onDividerPointerMove.bind(this);
        this.onDividerPointerUp = this.onDividerPointerUp.bind(this);
        this.onDividerPointerDown = this.onDividerPointerDown.bind(this);
        this.onDividerDoubleClick = this.onDividerDoubleClick.bind(this);
        this.updatePosition = throttleToFrame(this.updatePosition.bind(this));
        // Percent sizes depend on the element's own size through the min sizes, so
        // lay out again whenever that changes, not only on window resize.
        this._resizeObserver = new ResizeObserver(throttleToFrame(() => this.forceLayout()));
      }

      takeProperty(name) {
        if (!Object.prototype.hasOwnProperty.call(this, name)) return undefined;
        const value = this[name];
        delete this[name];
        return value;
      }

      get isVertical() {
        return this._isVertical;
      }

      set isVertical(value) {
        if (value === this._isVertical) return;
        this._isVertical = value;
        this._dividerSize = null;
        this.forceLayout();
      }

      get ratio() {
        return this._ratio;
      }

      set ratio(value) {
        if (value === this._ratio) return;
        this._ratio = value;
        this.forceLayout();
      }

      get originalRatio() {
        return this._originalRatio;
      }

      set originalRatio(value) {
        this._originalRatio = value;
      }

      get firstMinSize() {
        return this._firstMinSize;
      }

      set firstMinSize(value) {
        if (value === this._firstMinSize) return;
        this._firstMinSize = value;
        this.forceLayout();
      }

      get secondMinSize() {
        return this._secondMinSize;
      }

      set secondMinSize(value) {
        if (value === this._secondMinSize) return;
        this._secondMinSize = value;
        this.forceLayout();
      }

      get collapsed() {
        return this._collapsed;
      }

      set collapsed(value) {
        if (value === this._collapsed) return;
        this._collapsed = value;
        this.animateNextLayout();
        this.forceLayout();
      }

      // Opening and closing a panel animates; dragging doesn't. The divider
      // narrows with the panels, so nothing shifts when it goes.
      animateNextLayout() {
        if (this.childElementCount < 3) return;
        const [first, divider, second] = this.children;
        const extent = this._isVertical ? "height" : "width";
        first.style.transition = second.style.transition = `${extent} 200ms ease-in-out`;
        divider.style.transition = `${extent} 200ms ease-in-out, opacity 200ms ease-in-out`;
        clearTimeout(this._transitionTimer);
        this._transitionTimer = setTimeout(() => {
          first.style.transition = second.style.transition = divider.style.transition = "";
        }, 250);
      }

      // Mid-transition the divider's current size is in between, so the panels
      // are sized from the size it settles at.
      dividerSize(divider, extent) {
        if (this._dividerSize === null) {
          const { transition } = divider.style;
          const size = divider.style[extent];
          divider.style.transition = "none";
          divider.style[extent] = "";
          this._dividerSize = this._isVertical ? divider.offsetHeight : divider.offsetWidth;
          divider.style[extent] = size;
          divider.style.transition = transition;
        }
        return this._dividerSize;
      }

      forceLayout() {
        if (this.isConnected) this.layout(this.getBoundingClientRect());
      }

      updatePosition(clientX, clientY) {
        const rect = this.getBoundingClientRect();
        const ratio = this._isVertical ? (clientY - rect.top) / rect.height : (clientX - rect.left) / rect.width;
        this._ratio = this.clamp(ratio, rect);
        this.layout(rect);
      }

      // Keep each panel's min size, or split in proportion to them when
      // there's no room for both.
      clamp(ratio, rect) {
        const size = this._isVertical ? rect.height : rect.width;
        const first = this._firstMinSize;
        const second = this._secondMinSize;
        if (first + second >= size) return first + second === 0 ? 0.5 : first / (first + second);
        return Math.min(1 - second / size, Math.max(first / size, ratio));
      }

      layout(rect) {
        if (this.childElementCount < 3) return;
        if ((this._isVertical ? rect.height : rect.width) === 0) return;
        const [first, divider, second] = this.children;
        const extent = this._isVertical ? "height" : "width";
        const collapsed = this._collapsed !== null;
        const dividerSize = collapsed ? 0 : this.dividerSize(divider, extent);
        divider.inert = collapsed;
        divider.style.opacity = collapsed ? "0" : "";
        divider.style[extent] = collapsed ? "0px" : "";
        const target = { first: 0, second: 1 }[this._collapsed] ?? this._ratio;
        const ratio = this.clamp(target, rect);
        // The divider is centred on the ratio, taking half its size from each panel.
        const half = dividerSize / 2;
        first.style[extent] = `calc(${ratio * 100}% - ${half}px)`;
        second.style[extent] = `calc(${(1 - ratio) * 100}% - ${half}px)`;
      }

      onDividerPointerDown(event) {
        if (event.button !== 0) return;
        const [first, divider, second] = this.children;
        divider.setPointerCapture(event.pointerId);
        divider.dataset.dragging = "";
        this.style.cursor = this._isVertical ? "ns-resize" : "ew-resize";
        this.style.userSelect = "none";
        // Keep iframes and editors from swallowing the drag.
        first.style.pointerEvents = second.style.pointerEvents = "none";
        divider.addEventListener("pointermove", this.onDividerPointerMove);
        divider.addEventListener("pointerup", this.onDividerPointerUp);
        divider.addEventListener("pointercancel", this.onDividerPointerUp);
      }

      onDividerPointerMove(event) {
        this.updatePosition(event.clientX, event.clientY);
      }

      onDividerPointerUp() {
        const [first, divider, second] = this.children;
        delete divider.dataset.dragging;
        this.style.cursor = this.style.userSelect = "";
        first.style.pointerEvents = second.style.pointerEvents = "";
        divider.removeEventListener("pointermove", this.onDividerPointerMove);
        divider.removeEventListener("pointerup", this.onDividerPointerUp);
        divider.removeEventListener("pointercancel", this.onDividerPointerUp);
        this.dispatchEvent(new Event("resize"));
      }

      onDividerDoubleClick() {
        if (this._ratio === this._originalRatio) return;
        this.ratio = this._originalRatio;
        this.dispatchEvent(new Event("resize"));
      }

      connectedCallback() {
        this.children[1].addEventListener("pointerdown", this.onDividerPointerDown);
        this.children[1].addEventListener("dblclick", this.onDividerDoubleClick);
        this._resizeObserver.observe(this);
        this.forceLayout();
      }

      disconnectedCallback() {
        this._resizeObserver.disconnect();
      }
    },
  );

export default { start };
