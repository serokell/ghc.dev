<script lang="ts">
  // A small CodeMirror editor for plain text, such as the program's inputs:
  // vim mode applies to it as to the modules' editor. It fills the rest of
  // its parent (a flex column), or else it is as tall as its lines, up to
  // `maxHeight`.

  import { onMount, untrack } from "svelte";
  import { Compartment, EditorState, RangeSetBuilder } from "@codemirror/state";
  import { Decoration, EditorView, ViewPlugin, drawSelection, keymap, placeholder as placeholderText, type DecorationSet, type ViewUpdate } from "@codemirror/view";
  import { defaultKeymap, history, historyKeymap } from "@codemirror/commands";
  import { loadVim, vimExtension } from "./vim";

  interface Props {
    value: string;
    vimMode: boolean;
    // The id of the element that names the field.
    labelledBy: string;
    describedBy?: string;
    placeholder?: string;
    // Long lines wrap; otherwise the field scrolls sideways.
    wrap?: boolean;
    // Takes the rest of its parent, but never less than a few lines.
    fill?: boolean;
    // In pixels, with the border; none if left out.
    maxHeight?: number;
    // Lines tinted red, as wrong.
    wrong?: (line: string) => boolean;
  }

  let {
    value = $bindable(), vimMode, labelledBy, describedBy, placeholder = "", wrap = false, fill = false, maxHeight, wrong,
  }: Props = $props();

  let container: HTMLDivElement;
  let view: EditorView | undefined;
  const vimCompartment = new Compartment();

  const theme = EditorView.theme(
    {
      "&": { height: "100%", maxHeight: "var(--max-height, none)", color: "var(--text-bright)" },
      ".cm-scroller": { fontFamily: "var(--font-mono)", fontSize: "13px", lineHeight: "1.65", overflow: "auto",
        scrollbarWidth: "thin" },
      ".cm-content": { padding: "8px 0", caretColor: "var(--accent)" },
      ".cm-line": { padding: "0 12px" },
      ".cm-placeholder": { color: "var(--text-faint)" },
      "&.cm-focused": { outline: "none" },
      "&.cm-focused .cm-cursor": { borderLeftColor: "var(--accent)" },
      "&.cm-focused > .cm-scroller > .cm-selectionLayer .cm-selectionBackground, .cm-selectionBackground, ::selection":
        { backgroundColor: "rgba(171, 163, 207, 0.25)" },
      // As the modules' editor: vim's block cursor.
      ".cm-fat-cursor": { background: "var(--accent) !important", color: "var(--accent-ink) !important" },
      "&:not(.cm-focused) .cm-fat-cursor": { background: "none !important", outline: "1px solid var(--accent)" },
      ".cm-panels": { backgroundColor: "var(--panel-bar)", color: "var(--text)", borderTop: "1px solid var(--border)" },
      ".cm-vim-panel": { fontFamily: "var(--font-mono)", fontSize: "12px", padding: "2px 12px" },
      ".cm-vim-panel input": { color: "var(--text-bright)" },
      ".cm-wrong": { backgroundColor: "color-mix(in srgb, var(--error) 22%, transparent)" },
    },
    { dark: true },
  );

  // The wrong lines, as line decorations.
  const wrongLine = Decoration.line({ class: "cm-wrong" });
  function wrongLines(view: EditorView): DecorationSet {
    const builder = new RangeSetBuilder<Decoration>();
    if (wrong) {
      const doc = view.state.doc;
      for (let n = 1; n <= doc.lines; n++) {
        const line = doc.line(n);
        if (wrong(line.text)) builder.add(line.from, line.from, wrongLine);
      }
    }
    return builder.finish();
  }
  const wrongPlugin = ViewPlugin.fromClass(
    class {
      decorations: DecorationSet;
      constructor(view: EditorView) {
        this.decorations = wrongLines(view);
      }
      update(update: ViewUpdate) {
        if (update.docChanged) this.decorations = wrongLines(update.view);
      }
    },
    { decorations: (plugin) => plugin.decorations },
  );

  onMount(() => {
    view = new EditorView({
      parent: container,
      state: EditorState.create({
        doc: value,
        extensions: [
          // Vim goes before the other keymaps, so that it sees keys first.
          vimCompartment.of(vimExtension(vimMode, false)),
          history(),
          drawSelection(),
          keymap.of([...defaultKeymap, ...historyKeymap]),
          placeholderText(placeholder),
          wrap ? EditorView.lineWrapping : [],
          wrongPlugin,
          theme,
          EditorView.contentAttributes.of({
            "aria-labelledby": labelledBy,
            ...(describedBy ? { "aria-describedby": describedBy } : {}),
          }),
          EditorView.updateListener.of((update) => {
            if (update.docChanged) value = update.state.doc.toString();
          }),
        ],
      }),
    });
    return () => view?.destroy();
  });

  // A value set from outside, as by a link.
  $effect(() => {
    const text = value;
    untrack(() => {
      if (view && view.state.doc.toString() !== text) {
        view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text } });
      }
    });
  });

  $effect(() => {
    const enabled = vimMode;
    untrack(async () => {
      if (enabled) await loadVim();
      // It may have been turned off again while loading.
      if (enabled !== vimMode) return;
      view?.dispatch({ effects: vimCompartment.reconfigure(vimExtension(enabled, false)) });
    });
  });
</script>

<!-- The editor's own height leaves out the border. -->
<div
  class="field"
  class:fill
  style:--max-height={maxHeight === undefined ? null : `${maxHeight - 2}px`}
  bind:this={container}
></div>

<style>
  .field {
    display: flex;
    flex-direction: column;
    min-height: 0;
    background: rgba(0, 0, 0, 0.25);
    border: 1px solid var(--border);
    border-radius: 4px;
    overflow: hidden;
  }
  .fill {
    flex: 1 0 0;
    min-height: 5em;
  }
  .field:focus-within {
    border-color: var(--accent-dim);
  }
  .field :global(.cm-editor) {
    flex: 1;
    min-height: 0;
  }
</style>
