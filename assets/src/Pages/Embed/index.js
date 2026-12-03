import "../../Platform/RequestIdleCallback";
import NetworkAbsintheSocket from "../../Network/Absinthe/Socket";
import EllieUiIcon from "../../Ellie/Ui/Icon";
import EllieUiCodeEditor from "../../Ellie/Ui/CodeEditor";
import EllieUiOutput from "../../Ellie/Ui/Output";
import PagesEmbedMain from "./Main";
import * as Styles from "../../Platform/Styles";
import codeEditorCss from "../../Ellie/Ui/CodeEditor.css?inline";
import logoCss from "../../Ellie/Ui/Logo.css?inline";
import { Elm } from "./Main.elm";

Styles.inject(codeEditorCss, logoCss);

document.addEventListener("DOMContentLoaded", () => {
  let flags = {};

  const app = Elm.Pages.Embed.Main.init({ flags });

  NetworkAbsintheSocket.start(app);
  EllieUiOutput.start(app);
  EllieUiCodeEditor.start(app);
  EllieUiIcon.start(app);
  PagesEmbedMain.start(app);
});
