// Node globals the server's shared code uses, which Web Workers lack:
// process.cwd() and process.env, and setImmediate when a document changes.
// `versions` is there because, once a process exists, web-tree-sitter checks
// process.versions.node to detect Node.
globalThis.process ??= { env: {}, versions: {}, cwd: () => "/", platform: "browser" };
globalThis.setImmediate ??= (callback, ...args) => setTimeout(callback, 0, ...args);
globalThis.clearImmediate ??= (handle) => clearTimeout(handle);
