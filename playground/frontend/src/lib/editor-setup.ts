// What the modules' editor is, apart from what it knows of Haskell (GHC's
// highlighting, errors and types): its keys, its gutter and its look. The
// notebook's text is edited the same way.

import { EditorState, type Extension } from "@codemirror/state";
import { EditorView, drawSelection, highlightActiveLine, keymap, lineNumbers } from "@codemirror/view";
import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
import { bracketMatching, indentUnit } from "@codemirror/language";

const theme = EditorView.theme(
  {
    "&": { height: "100%", backgroundColor: "var(--panel)", color: "var(--text-bright)" },
    ".cm-scroller": { fontFamily: "var(--font-mono)", fontSize: "13px", lineHeight: "1.65" },
    ".cm-content": { padding: "12px 0", caretColor: "var(--accent)" },
    ".cm-gutters": { backgroundColor: "var(--panel)", color: "var(--text-faint)", border: "none" },
    ".cm-lineNumbers .cm-gutterElement": { padding: "0 14px 0 16px" },
    ".cm-activeLine": { backgroundColor: "rgba(255, 255, 255, 0.025)" },
    ".cm-activeLineGutter": { backgroundColor: "transparent", color: "var(--text-dim)" },
    "&.cm-focused .cm-cursor": { borderLeftColor: "var(--accent)" },
    "&.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground, .cm-selectionBackground, ::selection":
      { backgroundColor: "rgba(171, 163, 207, 0.25)" },
    ".cm-matchingBracket": { backgroundColor: "rgba(171, 163, 207, 0.2)", outline: "none" },
    "&.cm-focused": { outline: "none" },
    // Vim's block cursor and its status line.
    ".cm-fat-cursor": { background: "var(--accent) !important", color: "var(--accent-ink) !important" },
    "&:not(.cm-focused) .cm-fat-cursor": { background: "none !important", outline: "1px solid var(--accent)" },
    ".cm-panels": { backgroundColor: "var(--panel-bar)", color: "var(--text)", borderTop: "1px solid var(--border)" },
    ".cm-vim-panel": { fontFamily: "var(--font-mono)", fontSize: "12px", padding: "2px 14px" },
    ".cm-vim-panel input": { color: "var(--text-bright)" },
  },
  { dark: true },
);

// Vim, which goes before the other keymaps so that it sees keys first, is
// the editor's own to add.
export const editorSetup: Extension = [
  lineNumbers(),
  history(),
  drawSelection(),
  highlightActiveLine(),
  bracketMatching(),
  indentUnit.of("  "),
  EditorState.tabSize.of(2),
  keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
  theme,
];
