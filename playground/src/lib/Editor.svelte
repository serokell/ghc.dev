<script lang="ts">
  // A CodeMirror editor that shows one module at a time. Each module keeps
  // its own editor state, so switching tabs keeps its undo history,
  // selection and scroll position.

  import { onMount, untrack } from "svelte";
  import { Compartment, EditorState, StateEffect, StateField, Text, type Range } from "@codemirror/state";
  import { Decoration, EditorView, drawSelection, highlightActiveLine, hoverTooltip, keymap, lineNumbers, type DecorationSet } from "@codemirror/view";
  import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
  import { bracketMatching, indentUnit } from "@codemirror/language";
  import { setDiagnostics, type Diagnostic as EditorDiagnostic } from "@codemirror/lint";
  import { isHaskellFile, type Diagnostic, type HighlightSpan, type Highlights, type Ident } from "./compiler";
  import { codeName, codeUrl } from "./error-codes";
  import { loadVim, vimExtension, vimTabs } from "./vim";

  interface Props {
    // Which module is shown; `doc` is its text the first time it is shown.
    docId: number;
    doc: string;
    // Its file name: only a Haskell file is highlighted.
    name: string;
    // What a module is made of, as GHC parses it, for highlighting.
    highlight: (source: string) => Promise<Highlights>;
    // GHC's errors and warnings for the module that is shown.
    diagnostics: Diagnostic[];
    // Its identifiers, from the last check, and its text then; null if it
    // wasn't checked.
    idents: { source: string; list: Ident[] } | null;
    vimMode: boolean;
    onchange: (docId: number, text: string) => void;
    oncursor: (line: number, col: number) => void;
  }

  let { docId, doc, name, highlight, diagnostics, idents, vimMode, onchange, oncursor }: Props = $props();

  let container: HTMLDivElement;
  let view: EditorView | undefined;
  let shownId: number | undefined;
  const states = new Map<number, EditorState>();
  const vimCompartment = new Compartment();

  // Highlighting, only as GHC's parser reads the module: there is none
  // until it has, and none for a module it can't parse, which keeps what
  // it had, moved along with the edits since.
  const setHighlights = StateEffect.define<DecorationSet>();
  const highlights = StateField.define<DecorationSet>({
    create: () => Decoration.none,
    update(decorations, tr) {
      decorations = decorations.map(tr.changes);
      for (const effect of tr.effects) if (effect.is(setHighlights)) decorations = effect.value;
      return decorations;
    },
    provide: (field) => EditorView.decorations.from(field),
  });

  const marks = new Map<string, Decoration>();
  const mark = (kind: string) => {
    if (!marks.has(kind)) marks.set(kind, Decoration.mark({ class: `cm-hl-${kind}` }));
    return marks.get(kind)!;
  };

  // What to show a span as. Names are told apart by GHC (by namespace);
  // the other tokens by their text: a word is a keyword, other symbols are
  // reserved (::, =, ->), and brackets and commas are left as they are.
  function look(kind: HighlightSpan[0], text: string): string | null {
    switch (kind) {
      case "var":
        return null;
      case "varsym":
        return "operator";
      case "con":
      case "consym":
        return "constructor";
      case "type":
      case "typesym":
        return "type";
      case "lit":
        return "literal";
      case "comment":
        return text.startsWith("{-#") ? "pragma" : "comment";
      case "token":
        if (/^[A-Za-z_]/.test(text)) return "keyword";
        if (text.startsWith("{-#") || text === "#-}") return "pragma";
        if (/^[()[\]{},;`]+$/.test(text)) return null;
        return "reserved";
    }
  }

  function highlightDecorations(doc: Text, spans: HighlightSpan[]): DecorationSet {
    const ranges: Range<Decoration>[] = [];
    for (const [kind, startLine, startColumn, endLine, endColumn, qualifier] of spans) {
      let from = position(doc, startLine, startColumn);
      let to = position(doc, endLine, endColumn);
      // A name's span takes in its parentheses or backticks: (+), `elem`.
      if (kind !== "lit" && kind !== "comment" && kind !== "token") {
        while (from < to && "(` ".includes(doc.sliceString(from, from + 1))) from++;
        while (to > from && ")` ".includes(doc.sliceString(to - 1, to))) to--;
      }
      if (qualifier && to - from > qualifier) {
        ranges.push(mark("qualifier").range(from, from + qualifier));
        from += qualifier;
      }
      const look_ = to > from ? look(kind, doc.sliceString(from, to)) : null;
      if (look_) ranges.push(mark(look_).range(from, to));
    }
    return Decoration.set(ranges, true);
  }

  // Asking GHC: a while after the last edit, one question at a time. An
  // answer is used only if the text is still what was asked about.
  const highlightPause = 150;
  let highlightTimer: ReturnType<typeof setTimeout> | undefined;
  let highlightInFlight = false;
  let highlightAgain = false;

  function scheduleHighlight() {
    clearTimeout(highlightTimer);
    if (!view) return;
    if (!isHaskellFile(name)) {
      view.dispatch({ effects: setHighlights.of(Decoration.none) });
      return;
    }
    highlightTimer = setTimeout(requestHighlight, highlightPause);
  }

  async function requestHighlight() {
    if (!view || !isHaskellFile(name)) return;
    if (highlightInFlight) {
      highlightAgain = true;
      return;
    }
    const id = shownId;
    const source = view.state.doc.toString();
    highlightInFlight = true;
    const result = await highlight(source);
    highlightInFlight = false;
    if (highlightAgain) {
      highlightAgain = false;
      requestHighlight();
      return;
    }
    // The file may have stopped being Haskell meanwhile.
    if (!view || shownId !== id || !isHaskellFile(name) || view.state.doc.toString() !== source || !result.ok) return;
    view.dispatch({ effects: setHighlights.of(highlightDecorations(view.state.doc, result.spans)) });
  }

  // The identifiers, as the typechecker saw them at the last check, moved
  // along with the edits since. One that an edit touches is dropped: what
  // it is now is for the next check to say.
  interface IdentRange {
    from: number;
    to: number;
    ident: Ident;
  }
  const setIdents = StateEffect.define<IdentRange[]>();
  const identRanges = StateField.define<IdentRange[]>({
    create: () => [],
    update(ranges, tr) {
      // (An edit that leaves the text as it was, a paste of the same text,
      // isn't checked again, so it keeps them.)
      if (tr.docChanged && !tr.startState.doc.eq(tr.state.doc)) {
        ranges = ranges
          .filter((r) => !tr.changes.touchesRange(r.from, r.to))
          .map((r) => ({ ...r, from: tr.changes.mapPos(r.from, 1), to: tr.changes.mapPos(r.to, -1) }));
      }
      for (const effect of tr.effects) if (effect.is(setIdents)) ranges = effect.value;
      return ranges;
    },
  });

  // The spans are in the text that was checked; the editor's may have been
  // edited since. They're moved across the one edit that turns that text
  // into this, and those inside it are dropped.
  function showIdents(checked: { source: string; list: Ident[] } | null) {
    if (!view) return;
    const ranges: IdentRange[] = [];
    if (checked) {
      const old = Text.of(checked.source.split("\n"));
      const edit = difference(checked.source, view.state.doc.toString());
      const moved = (pos: number) => (pos <= edit.from ? pos : pos >= edit.to ? pos + edit.insert.length - (edit.to - edit.from) : null);
      for (const ident of checked.list) {
        const [startLine, startColumn, endLine, endColumn] = ident;
        const from = position(old, startLine, startColumn);
        const to = position(old, endLine, endColumn);
        if (to <= from || (edit.from < to && from < edit.to)) continue;
        const [f, t] = [moved(from), moved(to)];
        if (f !== null && t !== null) ranges.push({ from: f, to: t, ident });
      }
    }
    view.dispatch({ effects: setIdents.of(ranges) });
  }

  // On hover over an identifier, the innermost one there: its type, its
  // Unique, and the module it is from.
  const identTooltip = hoverTooltip((view, pos, side) => {
    let best: IdentRange | null = null;
    for (const r of view.state.field(identRanges)) {
      const inside = (r.from < pos || (r.from === pos && side > 0)) && (r.to > pos || (r.to === pos && side < 0));
      if (inside && (!best || r.to - r.from < best.to - best.from)) best = r;
    }
    if (!best) return null;
    const ident = best.ident;
    return { pos: best.from, end: best.to, above: true, create: () => ({ dom: renderIdent(ident) }) };
  });

  // As an error's message: a bar on top, here with cells for the Unique and
  // the module that the name is from; then the name with its type.
  function renderIdent([, , , , name, unique, type, module]: Ident): HTMLElement {
    const span = (className: string, textContent = "") => Object.assign(document.createElement("span"), { className, textContent });
    const dom = Object.assign(document.createElement("div"), { className: "cm-ident" });
    const bar = Object.assign(document.createElement("div"), { className: "cm-identBar" });
    const cell = (...parts: HTMLElement[]) => {
      const c = span("cm-identCell");
      c.append(...parts);
      return c;
    };
    bar.append(cell(span("cm-identLabel", "Unique:"), span("cm-identCode", unique)));
    if (module) bar.append(cell(span("cm-identLabel", "Module:"), span("cm-identCode", module)));
    const operator = !/^[A-Za-z_]/.test(name);
    const shown = operator ? `(${name})` : name;
    const signature = Object.assign(document.createElement("div"), { className: "cm-identType" });
    signature.textContent = type === null ? shown : `${shown} :: ${type}`;
    dom.append(bar, signature);
    return dom;
  }

  const theme = EditorView.theme(
    {
      "&": { height: "100%", backgroundColor: "var(--panel)", color: "var(--text-bright)" },
      ".cm-scroller": { fontFamily: "var(--font-mono)", fontSize: "13px", lineHeight: "1.65" },
      ".cm-content": { padding: "12px 0", caretColor: "var(--accent)" },
      ".cm-gutters": { backgroundColor: "var(--panel)", color: "var(--text-faint)", border: "none" },
      ".cm-lineNumbers .cm-gutterElement": { padding: "0 14px 0 16px" },
      ".cm-activeLine": { backgroundColor: "rgba(255, 255, 255, 0.025)" },
      ".cm-activeLineGutter": { backgroundColor: "transparent", color: "var(--text-dim)" },
      // GHC's reading of the module (highlightDecorations).
      ".cm-hl-keyword": { color: "var(--code-keyword)" },
      ".cm-hl-type, .cm-hl-constructor": { color: "var(--code-type)" },
      ".cm-hl-literal": { color: "var(--code-literal)" },
      ".cm-hl-comment, .cm-hl-pragma": { color: "var(--code-comment)" },
      ".cm-hl-reserved, .cm-hl-qualifier": { color: "var(--text-dim)" },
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
      // GHC's errors and warnings: an underline, and the message on hover.
      ".cm-lintRange": { backgroundImage: "none", textDecorationLine: "underline", textDecorationStyle: "wavy",
        textUnderlineOffset: "3px", textDecorationSkipInk: "none" },
      ".cm-lintRange-error": { textDecorationColor: "var(--error)" },
      ".cm-lintRange-warning": { textDecorationColor: "var(--warning)" },
      ".cm-tooltip": { backgroundColor: "var(--panel-bar)", color: "var(--text)", border: "1px solid var(--border-strong)",
        borderRadius: "4px" },
      ".cm-tooltip-lint": { padding: "0" },
      ".cm-diagnostic": { fontFamily: "var(--font-mono)", fontSize: "12px", lineHeight: "1.55", whiteSpace: "pre-wrap",
        padding: "8px 12px", maxWidth: "640px" },
      ".cm-diagnostic-error": { borderLeft: "3px solid var(--error)" },
      ".cm-diagnostic-warning": { borderLeft: "3px solid var(--warning)" },
      // A bar across the top of the message: what it is, and its error code,
      // linked to its page. It reaches the edges, past the message's padding.
      ".cm-diagnosticBar": { display: "flex", justifyContent: "space-between", alignItems: "baseline", gap: "24px",
        margin: "-8px -12px 8px", padding: "4px 12px", backgroundColor: "rgba(255, 255, 255, 0.04)",
        borderBottom: "1px solid var(--border)", fontFamily: "var(--font-sans)", whiteSpace: "nowrap" },
      // Centred by its capitals and baseline, as the eye centres it: a font's
      // box has more room below the baseline (for descenders) than above the
      // capitals, so centring the box puts the text high. Where the browser
      // can, the label is trimmed to its capitals, and the padding is the
      // room around them.
      "@supports (text-box: trim-both cap alphabetic)": {
        ".cm-diagnosticBar": { padding: "9px 12px" },
        ".cm-diagnosticSeverity": { textBox: "trim-both cap alphabetic" },
        ".cm-identCell": { padding: "10px 8px" },
        ".cm-identLabel": { textBox: "trim-both cap alphabetic" },
      },
      ".cm-diagnostic-error .cm-diagnosticSeverity": { color: "var(--error)" },
      ".cm-diagnostic-warning .cm-diagnosticSeverity": { color: "var(--warning)" },
      // No line height of its own: the label's sets the bar's, so that the
      // monospace font, sitting lower on the label's baseline, doesn't make
      // the bar taller below its text. As the Info tab's version.
      ".cm-diagnosticBar a": { fontFamily: "var(--font-mono)", lineHeight: "0", color: "var(--text-dim)",
        textDecorationColor: "var(--text-faint)", textUnderlineOffset: "3px" },
      ".cm-diagnosticBar a:hover": { color: "var(--text-bright)", textDecorationColor: "currentColor" },
      // An identifier on hover (renderIdent), in the same frame.
      ".cm-ident": { fontSize: "12px", maxWidth: "640px" },
      // Cells, as a table's: each with its own padding, as tall as the bar,
      // and a line between them.
      ".cm-identBar": { display: "flex", backgroundColor: "rgba(255, 255, 255, 0.04)",
        borderBottom: "1px solid var(--border)", fontFamily: "var(--font-sans)", color: "var(--text-dim)",
        whiteSpace: "nowrap" },
      ".cm-identCell": { display: "flex", alignItems: "baseline", gap: "4px", padding: "10px 8px" },
      ".cm-identCell + .cm-identCell": { borderLeft: "1px solid var(--border)" },
      // Centred as the error's bar is: the label trimmed to its capitals
      // where the browser can, and the monospace text without a line height
      // of its own.
      ".cm-identCode": { fontFamily: "var(--font-mono)", lineHeight: "0", color: "var(--text)" },
      ".cm-identType": { fontFamily: "var(--font-mono)", lineHeight: "1.55", whiteSpace: "pre-wrap", padding: "8px 8px",
        color: "var(--text-bright)" },
    },
    { dark: true },
  );

  function createState(text: string, id: number): EditorState {
    return EditorState.create({
      doc: text,
      extensions: [
        // Vim goes before the other keymaps, so that it sees keys first.
        vimCompartment.of(vimExtension(vimMode, true)),
        // Vim's gt and gT go through the modules' tabs.
        vimTabs.of(true),
        lineNumbers(),
        history(),
        drawSelection(),
        highlightActiveLine(),
        bracketMatching(),
        indentUnit.of("  "),
        EditorState.tabSize.of(2),
        keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
        highlights,
        identRanges,
        identTooltip,
        theme,
        EditorView.updateListener.of((update) => {
          if (update.docChanged) {
            onchange(id, update.state.doc.toString());
            scheduleHighlight();
          }
          if (update.docChanged || update.selectionSet) reportCursor(update.state);
        }),
      ],
    });
  }

  function reportCursor(state: EditorState) {
    const head = state.selection.main.head;
    const line = state.doc.lineAt(head);
    oncursor(line.number, head - line.from + 1);
  }

  // The position in `doc` of a line and column as GHC counts them: from 1,
  // with a tab moving to the next multiple of 8.
  function position(doc: Text, line: number, column: number): number {
    if (line > doc.lines) return doc.length;
    const { from, text } = doc.line(Math.max(line, 1));
    let col = 1;
    let i = 0;
    // A character outside the BMP is one column, and two code units.
    for (; i < text.length && col < column; i += text.codePointAt(i)! > 0xffff ? 2 : 1) {
      col = text[i] === "\t" ? (Math.floor((col - 1) / 8) + 1) * 8 + 1 : col + 1;
    }
    return from + i;
  }

  // A bar on top, with what the message is (an error or a warning) and its
  // error code, linked to its page; then the message.
  function renderMessage(d: Diagnostic): Node {
    const bar = document.createElement("div");
    bar.className = "cm-diagnosticBar";
    const severity = Object.assign(document.createElement("span"), {
      className: "cm-diagnosticSeverity", textContent: d.severity === "error" ? "Error" : "Warning",
    });
    bar.append(severity);
    if (d.code !== null) {
      const name = codeName(d.code);
      bar.append(Object.assign(document.createElement("a"), {
        href: codeUrl(name), target: "_blank", rel: "noopener", textContent: name,
      }));
    }
    const message = document.createElement("div");
    message.textContent = d.message;
    const node = document.createDocumentFragment();
    node.append(bar, message);
    return node;
  }

  function showDiagnostics(list: Diagnostic[]) {
    if (!view) return;
    const doc = view.state.doc;
    const converted = list.map((d): EditorDiagnostic => {
      let from = position(doc, d.start.line, d.start.column);
      let to = position(doc, d.end.line, d.end.column);
      // An empty span (say, a parse error at the end of the file) still
      // needs a character to underline.
      if (to <= from) [from, to] = from < doc.length ? [from, from + 1] : [Math.max(from - 1, 0), from];
      return {
        from,
        to,
        severity: d.severity,
        message: d.message,
        renderMessage: () => renderMessage(d),
      };
    });
    view.dispatch(setDiagnostics(view.state, converted));
  }

  function show(id: number) {
    if (!view || id === shownId) return;
    if (shownId !== undefined) states.set(shownId, view.state);
    view.setState(states.get(id) ?? createState(doc, id));
    // Its text may have been changed while it was hidden (by a rename).
    replaceText(doc);
    // The vim setting may have changed while this module was hidden.
    view.dispatch({ effects: vimCompartment.reconfigure(vimExtension(vimMode, true)) });
    shownId = id;
    reportCursor(view.state);
    view.focus();
    scheduleHighlight();
  }

  // Text set from outside, as when a rename changes the module's name. As an
  // edit of only what differs, so that it can be undone, and the cursor
  // stays where it was.
  function replaceText(text: string) {
    if (!view) return;
    const old = view.state.doc.toString();
    if (old === text) return;
    view.dispatch({ changes: difference(old, text) });
  }

  // The one edit that turns `old` into `text`: what lies between the text
  // they start with and the text they end with.
  function difference(old: string, text: string): { from: number; to: number; insert: string } {
    let from = 0;
    while (from < old.length && from < text.length && old[from] === text[from]) from++;
    let end = 0;
    while (end < old.length - from && end < text.length - from && old[old.length - 1 - end] === text[text.length - 1 - end]) end++;
    return { from, to: old.length - end, insert: text.slice(from, text.length - end) };
  }

  onMount(() => {
    view = new EditorView({ parent: container });
    show(docId);
    return () => view?.destroy();
  });

  $effect(() => {
    const id = docId;
    const list = diagnostics;
    const checked = idents;
    untrack(() => {
      show(id);
      showDiagnostics(list);
      showIdents(checked);
    });
  });

  $effect(() => {
    const text = doc;
    untrack(() => {
      if (shownId === docId) replaceText(text);
    });
  });

  // A renamed file may become, or stop being, Haskell.
  $effect(() => {
    void name;
    untrack(scheduleHighlight);
  });

  $effect(() => {
    const enabled = vimMode;
    untrack(async () => {
      if (enabled) await loadVim();
      // It may have been turned off again while loading.
      if (enabled !== vimMode) return;
      view?.dispatch({ effects: vimCompartment.reconfigure(vimExtension(enabled, true)) });
      view?.focus();
    });
  });
</script>

<div class="editor" bind:this={container}></div>

<style>
  .editor {
    flex: 1;
    min-height: 0;
  }
</style>
