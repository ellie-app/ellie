import CodeMirror from "codemirror/lib/codemirror.js";
import "codemirror/mode/elm/elm.js";
import "codemirror/mode/htmlmixed/htmlmixed.js";
import "codemirror/addon/lint/lint.js";
import "codemirror/addon/selection/active-line.js";
import * as Styles from "../../../Platform/Styles";
import codemirrorCss from "codemirror/lib/codemirror.css?inline";
import lintCss from "codemirror/addon/lint/lint.css?inline";
import materialCss from "codemirror/theme/material.css?inline";

Styles.inject(codemirrorCss, lintCss, materialCss);

export default CodeMirror;
