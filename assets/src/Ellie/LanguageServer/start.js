// The editor's hook into the language server, loaded only when used: the
// client and its worker are a separate chunk.
export default {
  setProject(elmJson) {
    import("../LanguageServer.js").then(({ setProject }) => setProject(elmJson));
  },
};
