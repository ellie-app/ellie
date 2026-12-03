// Appends each stylesheet to <head> as its own <style> element, in order.
export const inject = (...sheets) => {
  for (const css of sheets) {
    const style = document.createElement("style");
    style.textContent = css;
    document.head.appendChild(style);
  }
};
