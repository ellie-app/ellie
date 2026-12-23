import { Elm } from "./Main.elm";
import Clipboard from "../Ellie/Clipboard.js";
import Compiler from "../Ellie/Compiler.js";
import CodeEditor from "../Ellie/Ui/CodeEditor.js";
import Formatter from "../Ellie/Formatter.js";
import Modal from "../Ellie/Ui/Modal.js";
import Output from "../Ellie/Ui/Output.js";
import Shortcuts from "../Ellie/Ui/Shortcuts.js";
import SplitPane from "../Ellie/Ui/SplitPane.js";
import Theme from "../Ellie/Theme.js";
import Zip from "../Ellie/Zip.js";
import LanguageServer from "../Ellie/LanguageServer/start.js";
import { openExample } from "./example.js";
import {
  loadDraft,
  loadSettings,
  markStarted,
  markStarting,
  neverStarted,
  saveDraft,
  saveSettings,
} from "../Ellie/Storage.js";

const settings = loadSettings();
// Before anything reads the address, which this changes.
const example = openExample();

const app = Elm.App.Main.init({
  flags: {
    draft: example ?? loadDraft(),
    settings,
    viewportWidth: window.innerWidth,
    // Links and embeds are absolute.
    origin: location.origin,
    // Shortcuts show ⌘ and use it instead of Ctrl on Apple platforms.
    isMac: /mac|iphone|ipad/i.test(navigator.userAgentData?.platform ?? navigator.platform),
    // This project's program froze the page the last time it was open.
    neverStarted: neverStarted(),
  },
});

app.ports.saveDraft.subscribe(saveDraft);
app.ports.saveSettings.subscribe(saveSettings);

Clipboard.start(app);
Theme.start(app, settings);
Compiler.start(app, { onProject: LanguageServer.setProject });
Formatter.start(app);
CodeEditor.start(app);
Modal.start(app);
Output.start(app, { onStarting: markStarting, onStarted: markStarted });
Shortcuts.start(app);
SplitPane.start(app);
Zip.start(app);
