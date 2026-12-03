/**
 * I want to generate this file eventually. This is roughly how I want it to work:
 * 1. Crawl the Elm dependency graph for a specified entry point module
 * 2. Get topological sort of imports, somehow
 * 2. Iterate each module name and see if there are corresponding auxillary code files
 *    - JavaScript files can expose `imports`, `flags`, and `start`. The `imports`
 *      function lets you do async imports so you can take advantage of the bundler's
 *      code splitting. The `flags` function lets you add values to the flags that
 *      will be passed to start the app. The `start` function takes the started app
 *      and does whatever it wants. Maybe it's making a custom element. Maybe it's
 *      setting up ports. Anything.
 *    - CSS files just load
 *    - SVG files load async and inject into the body
 * 3. Generate the index.js file and call the JavaScript interface functions in
 *    topological order of module imports.
 */

import "../../Platform/RequestIdleCallback";
import NetworkAbsintheSocket from "../../Network/Absinthe/Socket";
import EllieUiIcon from "../../Ellie/Ui/Icon";
import EllieUiMenu from "../../Ellie/Ui/Menu";
import EllieUiCopyText from "../../Ellie/Ui/CopyText";
import EllieUiSplitPane from "../../Ellie/Ui/SplitPane";
import EllieUiCodeEditor from "../../Ellie/Ui/CodeEditor";
import EllieUiOutput from "../../Ellie/Ui/Output";
import * as Styles from "../../Platform/Styles";
import codeEditorCss from "../../Ellie/Ui/CodeEditor.css?inline";
import setupCss from "./Views/Setup.css?inline";
import mainCss from "./Main.css?inline";
import Main from "./Main";
import { Elm } from "./Main.elm";

Styles.inject(codeEditorCss, setupCss, mainCss);

document.addEventListener("DOMContentLoaded", () => {
  let flags = {};
  flags = Main.flags(flags);

  const app = Elm.Pages.Editor.Main.init({ flags });

  NetworkAbsintheSocket.start(app);
  EllieUiIcon.start(app);
  EllieUiMenu.start(app);
  EllieUiCopyText.start(app);
  EllieUiSplitPane.start(app);
  EllieUiCodeEditor.start(app);
  EllieUiOutput.start(app);
  Main.start(app);
});
