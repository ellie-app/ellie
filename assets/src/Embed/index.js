// The embed page (/embed): a project, read-only, for iframes on other sites.
// Its own bundle, without the editor's palette, formatter or language server.
import { Elm } from "./Main.elm";
import Compiler from "../Ellie/Compiler.js";
import CodeEditor from "../Ellie/Ui/CodeEditor.js";
import Output from "../Ellie/Ui/Output.js";
import Theme from "../Ellie/Theme.js";
import { loadDraft, loadSettings } from "../Ellie/Storage.js";

// /embed shows this browser's draft; /embed/:id a saved revision, fetched by
// the Elm side.
const draft = loadDraft();
if (!/^\/embed\/./.test(location.pathname)) document.title = draft?.title ? `${draft.title} · Ellie` : "Ellie";
Theme.follow(loadSettings());

const app = Elm.Embed.Main.init({
  node: document.getElementById("embed"),
  flags: {
    draft,
    path: location.pathname,
    panel: new URLSearchParams(location.search).get("panel"),
  },
});

Compiler.start(app);
CodeEditor.start(app);
Output.start(app);
