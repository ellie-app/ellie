// Safari does not implement requestIdleCallback.
if (typeof window.requestIdleCallback === "undefined") {
  window.requestIdleCallback = callback => {
    const start = Date.now();
    return setTimeout(() => {
      callback({
        didTimeout: false,
        timeRemaining: () => Math.max(0, 50 - (Date.now() - start))
      });
    }, 1);
  };
  window.cancelIdleCallback = id => clearTimeout(id);
}
