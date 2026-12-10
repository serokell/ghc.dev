<script lang="ts">
  // A notebook cell's input: a small editor that grows with its lines, and
  // completes names and modules as GHCi's Tab does (suggest): the rest of
  // the word being typed is shown shaded after the caret, and Tab takes it.
  import { onMount, untrack } from "svelte";
  import { Compartment, EditorState, StateEffect, StateField } from "@codemirror/state";
  import { Decoration, EditorView, WidgetType, drawSelection, keymap, placeholder as placeholderText } from "@codemirror/view";
  import { defaultKeymap, history, historyKeymap, insertNewline } from "@codemirror/commands";
  import { suggest, type Completions } from "./completion";

  interface Props {
    value: string;
    label: string;
    disabled?: boolean;
    placeholder?: string;
    // What the last successful load had in scope; null for no completion.
    completions: Completions | null;
    onchange: (text: string) => void;
    // Enter, without Shift (Shift+Enter starts a new line).
    onenter: () => void;
    // The up or down arrow on the first or last line: true if it was used
    // (to browse the history).
    onarrow?: (direction: -1 | 1) => boolean;
    onescape?: () => void;
    onblur?: () => void;
  }

  let { value, label, disabled = false, placeholder, completions, onchange, onenter, onarrow, onescape, onblur }: Props =
    $props();

  let element: HTMLDivElement;
  let view: EditorView;
  const editable = new Compartment();
  // While the text is being set from outside, which isn't a change to
  // report.
  let syncing = false;
  const shownPlaceholder = new Compartment();

  export function focus() {
    view.focus();
  }

  const onFirstLine = (state: EditorState) => state.doc.lineAt(state.selection.main.head).number === 1;
  const onLastLine = (state: EditorState) => state.doc.lineAt(state.selection.main.head).number === state.doc.lines;

  // The suggestion: what would complete the word before the caret, and
  // where. Only while typing (or deleting) at the end of a word: moving the
  // caret, or any other change, drops it.
  const dismiss = StateEffect.define<null>();
  const suggestion = StateField.define<{ pos: number; text: string } | null>({
    create: () => null,
    update(current, tr) {
      if (tr.effects.some((e) => e.is(dismiss))) return null;
      if (!tr.docChanged) return tr.selection ? null : current;
      if (!tr.isUserEvent("input.type") && !tr.isUserEvent("delete")) return null;
      const { empty, head } = tr.state.selection.main;
      // Not in the middle of a word.
      if (!empty || /[\w'!#$%&*+./<=>?@\\^|~:-]/.test(tr.state.sliceDoc(head, head + 1))) return null;
      const text = suggest(tr.state.sliceDoc(0, head), completions);
      return text ? { pos: head, text } : null;
    },
    provide: (field) =>
      EditorView.decorations.from(field, (s) =>
        s ? Decoration.set([Decoration.widget({ widget: new Ghost(s.text), side: 1 }).range(s.pos)]) : Decoration.none,
      ),
  });

  class Ghost extends WidgetType {
    readonly text: string;
    constructor(text: string) {
      super();
      this.text = text;
    }
    eq(other: Ghost) {
      return other.text === this.text;
    }
    toDOM() {
      return Object.assign(document.createElement("span"), { className: "cm-ghost", textContent: this.text });
    }
  }

  function accept(v: EditorView): boolean {
    const s = v.state.field(suggestion);
    if (!s) return false;
    v.dispatch({
      changes: { from: s.pos, insert: s.text },
      selection: { anchor: s.pos + s.text.length },
      userEvent: "input.complete",
    });
    return true;
  }

  // Above the editor's own keys. Enter runs the cell; Tab takes the
  // suggestion, if there is one, and Escape drops it. The arrows, on the
  // first or last line, browse the history.
  const keys = keymap.of([
    { key: "Enter", run: () => (onenter(), true) },
    { key: "Shift-Enter", run: insertNewline },
    { key: "Tab", run: accept },
    {
      key: "Escape",
      run: (v) =>
        v.state.field(suggestion)
          ? (v.dispatch({ effects: dismiss.of(null) }), true)
          : (onescape?.(), onescape !== undefined),
    },
    { key: "ArrowUp", run: (v) => onFirstLine(v.state) && (onarrow?.(-1) ?? false) },
    { key: "ArrowDown", run: (v) => onLastLine(v.state) && (onarrow?.(1) ?? false) },
  ]);

  const theme = EditorView.theme(
    {
      "&": { flex: "1", minWidth: "0", color: "var(--text-bright)" },
      "&.cm-focused": { outline: "none" },
      ".cm-scroller": { fontFamily: "var(--font-mono)", fontSize: "13px", lineHeight: "1.65" },
      ".cm-content": { padding: "5px 0", caretColor: "var(--accent)" },
      // Centred by its capitals and baseline, as the eye centres it, where
      // the browser can trim the text to them: a font's box has more room
      // below the baseline (for descenders) than above the capitals. The
      // first line's top and the last's bottom are trimmed, and the padding
      // makes up for them, so that the cell is as tall as untrimmed. As the
      // prompt beside it (Notebook).
      "@supports (text-box: trim-both cap alphabetic)": {
        ".cm-content": { textBox: "trim-both cap alphabetic", padding: "calc((1lh - 1cap) / 2 + 5px) 0" },
      },
      ".cm-line": { padding: "0 10px" },
      "&.cm-focused .cm-cursor": { borderLeftColor: "var(--accent)" },
      "&.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground, .cm-selectionBackground, ::selection":
        { backgroundColor: "rgba(171, 163, 207, 0.25)" },
      ".cm-placeholder": { color: "var(--text-faint)" },
      // The suggestion, shaded as the placeholder; only in the cell being
      // typed in.
      ".cm-ghost": { color: "var(--text-faint)" },
      "&:not(.cm-focused) .cm-ghost": { display: "none" },
    },
    { dark: true },
  );

  onMount(() => {
    view = new EditorView({
      parent: element,
      state: EditorState.create({
        doc: untrack(() => value),
        extensions: [
          keys,
          history(),
          drawSelection(),
          keymap.of([...defaultKeymap, ...historyKeymap]),
          suggestion,
          editable.of(EditorView.editable.of(!untrack(() => disabled))),
          shownPlaceholder.of(placeholderText(untrack(() => placeholder) ?? "")),
          EditorView.contentAttributes.of({ "aria-label": untrack(() => label), spellcheck: "false", autocorrect: "off",
            autocapitalize: "off" }),
          theme,
          EditorView.updateListener.of((update) => {
            if (update.docChanged && !syncing) onchange(update.state.doc.toString());
          }),
          EditorView.domEventHandlers({ blur: () => onblur?.() }),
        ],
      }),
    });
    return () => view.destroy();
  });

  // A value from outside (the history, an undone edit): the caret goes to
  // its end.
  $effect(() => {
    const text = value;
    if (!view || text === view.state.doc.toString()) return;
    syncing = true;
    try {
      view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text }, selection: { anchor: text.length } });
    } finally {
      syncing = false;
    }
  });

  $effect(() => {
    const off = disabled;
    view?.dispatch({ effects: [editable.reconfigure(EditorView.editable.of(!off)), dismiss.of(null)] });
  });

  $effect(() => {
    const text = placeholder ?? "";
    view?.dispatch({ effects: shownPlaceholder.reconfigure(placeholderText(text)) });
  });
</script>

<div class="input" class:disabled bind:this={element}></div>

<style>
  .input {
    flex: 1;
    min-width: 0;
    display: flex;
  }
</style>
