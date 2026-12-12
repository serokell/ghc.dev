<script lang="ts">
  import { tick, untrack } from "svelte";
  import type { Evaluation, GhciOutput, GhciResult } from "./compiler";
  import OutputView from "./OutputView.svelte";
  import CellInput from "./CellInput.svelte";
  import type { Completions } from "./completion";

  interface Props {
    // While some module doesn't compile, the notebook is grayed out and
    // takes no input, but keeps its cells and its history.
    paused: boolean;
    // Whether its tab is shown. Opening the tab puts the caret in the new
    // cell.
    active: boolean;
    // Changes whenever GHC's session starts afresh (Compiler.session),
    // which loses the notebook's bindings. Every cell since the last Reset
    // then runs again, refreshing its output.
    session: number;
    // Changes with every edit of the modules. An edit during a cell
    // interrupts it, as its code may be stale: it runs again with the
    // others once the edit is loaded.
    edits: number;
    // The cells to start with, from a link; they run with the first
    // session.
    initial: string[];
    // What the last successful load had in scope, for completion.
    completions: Completions | null;
    // The cells' inputs, whenever they change.
    onchange: (inputs: string[]) => void;
    // Evaluates a line, as Compiler.ghci.
    onevaluate: (input: string, options: Evaluation<GhciOutput>) => Promise<GhciResult | null>;
    onreset: () => Promise<void>;
  }

  let { paused, active, session, edits, initial, completions, onchange, onevaluate, onreset }: Props = $props();

  interface Cell {
    input: string;
    // null until it has been evaluated.
    output: string | null;
    // Characters printed beyond what is kept.
    omitted: number;
    // The output is from before the latest load, and is being refreshed.
    stale: boolean;
    // The visitor interrupted it; it isn't run again.
    stopped: boolean;
    // It has been evaluating for a while. Only then does it offer
    // Interrupt: most lines finish at once, and the button would flash.
    slow: boolean;
  }

  let cells = $state<Cell[]>(
    untrack(() => initial).map((input) => ({ input, output: null, omitted: 0, stale: false, stopped: false, slow: false })),
  );
  let input = $state("");
  // The names in scope since a line changed them (an import, a binding);
  // null for the load's. A new load or a Reset drops them, as GHC does.
  let lineNames = $state<string[] | null>(null);
  let scope = $derived(completions && lineNames ? { ...completions, names: lineNames } : completions);
  $effect(() => {
    void completions;
    lineNames = null;
  });
  let busy = $state(false);
  let history: string[] = untrack(() => [...initial]);
  // Position in `history` while browsing it with the arrow keys; equal to
  // its length when not browsing.
  let historyIndex = history.length;
  let screen: HTMLDivElement;
  let screenHeight = $state(0);
  // The most rows of output a cell shows: as many as fit in the notebook
  // along with the cell's input and footer, and the new cell under it. The
  // room those take: the notebook's padding, the cell's input row, border
  // and footer, the gap, and the new cell, rounded up. OutputView's rows
  // are 20px high.
  const reserve = 140;
  let maxRows = $derived(Math.max(5, Math.floor((screenHeight - reserve) / 20)));
  let field: CellInput;
  // Bumped to abandon a replay, when a newer session or a Reset comes: the
  // answer to the line it was evaluating is then ignored.
  let replayToken = 0;

  async function scrollDown() {
    await tick();
    screen.scrollTop = screen.scrollHeight;
  }

  // How long a cell evaluates, in milliseconds, before it offers Interrupt.
  const slowAfter = 1000;

  // The line being evaluated: its cell, the way to abort it, and whether
  // an edit did.
  let evaluating: { cell: Cell; controller: AbortController; byEdit: boolean } | null = null;

  // An edit interrupts the line being evaluated (spec: NbOnEdit).
  $effect(() => {
    void edits;
    untrack(() => {
      if (evaluating && !evaluating.byEdit) {
        evaluating.byEdit = true;
        evaluating.controller.abort();
      }
    });
  });

  // The visitor's Interrupt (spec: NbInterrupt).
  function interrupt() {
    evaluating?.controller.abort();
  }

  // Evaluates a cell, for the replay (or submission) with this token.
  // Returns whether to go on to the next cell (spec: CellDone): not after an
  // edit or a restart, as the next session's replay evaluates them all
  // again, nor once a newer replay has taken over.
  async function evaluate(cell: Cell, token: number): Promise<boolean> {
    const current = { cell, controller: new AbortController(), byEdit: false };
    evaluating = current;
    const timer = setTimeout(() => token === replayToken && (cell.slow = true), slowAfter);
    const result = await onevaluate(cell.input, {
      onOutput: (o) => {
        if (token !== replayToken) return;
        // The old output stays, dimmed, until the new one starts.
        cell.stale = false;
        cell.output = o.output;
        cell.omitted = o.omitted;
      },
      signal: current.controller.signal,
    });
    clearTimeout(timer);
    if (token !== replayToken) return false;
    evaluating = null;
    cell.slow = false;
    const byVisitor = current.controller.signal.aborted && !current.byEdit;
    if (result) {
      cell.output = result.output;
      cell.omitted = result.omitted;
      if (result.names) lineNames = result.names;
      // Interrupted by an edit, not by the visitor: it runs again after the
      // edit's load, and its output till then is of the code before it.
      cell.stopped = byVisitor && result.interrupted;
      cell.stale = current.byEdit;
    } else if (byVisitor) {
      // Aborted before it started.
      cell.stopped = true;
    } else {
      // GHC was restarted: the next session evaluates it again.
      cell.stale = true;
    }
    return !current.byEdit && (result !== null || byVisitor);
  }

  // `:reload`, or a prefix of it from `:r`, as in GHCi.
  const isReload = (text: string) => text.length >= 2 && ":reload".startsWith(text);

  async function submit() {
    // A trailing newline would end up in GHC's output (as in :type's).
    const text = input.trimEnd();
    if (text.trim() === "") return;
    input = "";
    history.push(text);
    historyIndex = history.length;
    // Not a cell of its own: it runs the cells again, from fresh bindings,
    // as for IO actions whose output changes from run to run.
    if (isReload(text.trim())) {
      replay(true);
      return;
    }
    cells.push({ input: text, output: null, omitted: 0, stale: false, stopped: false, slow: false });
    const cell = cells[cells.length - 1];
    busy = true;
    scrollDown();
    const token = replayToken;
    await evaluate(cell, token);
    if (token === replayToken) busy = false;
    scrollDown();
  }

  // Runs the cells again. `fresh` drops the bindings first, for when the
  // session itself hasn't changed (an earlier cell was edited, or :r).
  // The line being evaluated is aborted, and its answer ignored (spec:
  // NbReplay).
  async function replay(fresh: boolean) {
    const token = abandon();
    const runnable = cells.filter((c) => !c.stopped);
    for (const c of runnable) c.stale = true;
    if (runnable.length === 0 && !fresh) {
      busy = false;
      return;
    }
    busy = true;
    if (fresh) {
      lineNames = null;
      await onreset();
      if (token !== replayToken) return;
    }
    for (const c of runnable) {
      // After an edit, the rest would run with the code before it: they
      // wait, stale, for the edit's load, which runs them all again.
      if (!(await evaluate(c, token))) break;
    }
    if (token === replayToken) busy = false;
  }

  // Abandons the replay or the line in progress, if any: returns the new
  // token.
  function abandon(): number {
    evaluating?.controller.abort();
    if (evaluating) evaluating.cell.slow = false;
    evaluating = null;
    return ++replayToken;
  }

  $effect(() => {
    const inputs = cells.map((c) => c.input);
    untrack(() => onchange(inputs));
  });

  $effect(() => {
    if (active) untrack(() => !paused && field.focus());
  });

  $effect(() => {
    void session;
    untrack(() => replay(false));
  });

  // Enter runs the cell, Shift+Enter starts a new line in it. The arrows,
  // on its first or last line, browse the history.
  function enter() {
    if (!busy && !paused) submit();
  }
  function browse(direction: -1 | 1): boolean {
    if (direction < 0 ? historyIndex === 0 : historyIndex === history.length) return false;
    historyIndex += direction;
    input = history[historyIndex] ?? "";
    return true;
  }

  // Editing an earlier cell: change it and press Enter to run the notebook
  // again with the change. Escape (or leaving the cell) undoes the change;
  // a cell emptied and run is removed.
  let editing = $state<number | null>(null);
  let editText = $state("");

  function edit(i: number, text: string) {
    editing = i;
    editText = text;
  }

  // The cell shows its input again.
  function undoEdit(i: number) {
    if (editing === i) editing = null;
  }

  function commitEdit() {
    const i = editing!;
    editing = null;
    editText = editText.trimEnd();
    if (editText === cells[i].input) return;
    if (editText.trim() === "") {
      cells.splice(i, 1);
    } else {
      cells[i] = { input: editText, output: null, omitted: 0, stale: false, stopped: false, slow: false };
      history.push(editText);
      historyIndex = history.length;
    }
    replay(true);
  }

  async function reset() {
    editing = null;
    abandon();
    busy = true;
    lineNames = null;
    await onreset();
    cells = [];
    history = [];
    historyIndex = 0;
    busy = false;
    field.focus();
  }

  // Clicking the empty part of the notebook focuses the new cell, unless it
  // selects text.
  function focusNew(event: MouseEvent) {
    if (event.target !== event.currentTarget) return;
    if (!paused && (window.getSelection()?.isCollapsed ?? true)) field.focus();
  }
</script>

<section class="notebook" class:paused aria-label="Notebook">
  <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions -->
  <div
    class="screen"
    style:--prompt-chars={String(cells.length).length + 2}
    bind:this={screen}
    bind:clientHeight={screenHeight}
    onclick={focusNew}
  >
    {#each cells as cell, i (i)}
      {@const edited = editing === i}
      {@const superseded = editing !== null && i > editing}
      <div class="cell" class:edited class:superseded>
        <div class="mono field">
          <span class="prompt" aria-hidden="true">[{i}]</span>
          <CellInput
            value={edited ? editText : cell.input}
            label="Cell {i}"
            disabled={paused}
            completions={scope}
            onchange={(text) => edit(i, text)}
            onenter={() => editing === i && commitEdit()}
            onescape={() => undoEdit(i)}
            onblur={() => undoEdit(i)}
          />
        </div>
        {#if edited}
          <div class="hint">
            <span>Enter: submit modification</span>
            <span>Esc: cancel modification</span>
            <span>Shift+Enter: line break</span>
          </div>
        {:else if (cell.output !== null && cell.output !== "") || cell.slow}
          {@const stale = cell.stale || (editing !== null && i >= editing)}
          <div class="output">
            {#if cell.output}
              <div class:stale>
                <OutputView text={cell.output} {maxRows} codes label="Output of cell {i}" />
              </div>
            {/if}
            <!-- What was discarded, and the way to stop the cell while it
                 runs. The button isn't dimmed with stale output. -->
            {#if cell.omitted > 0 || cell.slow}
              <div class="footer">
                {#if cell.slow}
                  <button class="button interrupt" onclick={interrupt}>Interrupt</button>
                {/if}
                {#if cell.omitted > 0}
                  <span class="omitted" class:stale>{cell.omitted.toLocaleString("en")} characters discarded</span>
                {/if}
              </div>
            {/if}
          </div>
        {/if}
      </div>
    {/each}
    <div class="last">
      <div class="cell new" class:busy>
        <div class="mono field">
          <span class="prompt" aria-hidden="true">[{cells.length}]</span>
          <CellInput
            bind:this={field}
            value={input}
            label="New cell"
            disabled={paused}
            placeholder={paused ? "Paused until every module compiles" : undefined}
            completions={scope}
            onchange={(text) => (input = text)}
            onenter={enter}
            onarrow={browse}
          />
        </div>
      </div>
      <button
        class="button reload"
        onclick={() => replay(true)}
        disabled={busy || paused}
        aria-label="Reload"
        title="Run the cells again (:reload)"
      >
        <svg width="13" height="13" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" stroke-linejoin="round"><path d="M23 4v6h-6" /><path d="M20.5 15a9 9 0 1 1-2.1-9.4L23 10" /></svg>
      </button>
      <button class="button reset" onclick={reset} disabled={busy}>Reset</button>
    </div>
  </div>
</section>

<style>
  .notebook {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .button {
    flex-shrink: 0;
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
    font-size: 12px;
    padding: 0 10px;
    border-radius: 4px;
    cursor: pointer;
  }
  .button:hover:not(:disabled) {
    color: var(--text-bright);
    background: var(--tab-hover);
  }
  .button:disabled {
    color: var(--text-faint);
    cursor: default;
  }
  /* The new cell, and Reload and Reset on its right. */
  .last {
    flex-shrink: 0;
    display: flex;
    align-items: flex-start;
    gap: 8px;
  }
  .last .cell {
    flex: 1;
    min-width: 0;
  }
  /* As tall as a cell of one line: its line, its padding and its border. */
  .last .button {
    height: calc(13px * 1.65 + 12px);
  }
  .reload {
    padding: 0 8px;
  }
  .reload svg {
    display: block;
  }
  .footer {
    display: flex;
    align-items: center;
    gap: 12px;
  }
  .interrupt {
    padding: 2px 10px;
  }
  .screen {
    flex: 1;
    min-height: 0;
    padding: 12px 16px;
    overflow: auto;
    display: flex;
    flex-direction: column;
    gap: 10px;
    cursor: text;
  }
  /* A cell is one block: an input box with a prompt on its left, and the
     output under it. The input box shows that the cell is editable. */
  .cell {
    flex-shrink: 0;
    border: 1px solid var(--border);
    border-radius: 4px;
    overflow: hidden;
  }
  .notebook:not(.paused) .cell:hover:not(:focus-within, .edited) {
    border-color: var(--border-strong);
  }
  .cell:focus-within,
  .cell.edited {
    border-color: var(--border-focus);
  }
  .cell.new {
    border-style: dashed;
  }
  .cell.new:focus-within {
    border-style: solid;
  }
  .field {
    display: flex;
    align-items: stretch;
    background: rgba(0, 0, 0, 0.25);
  }
  /* The cell's number, at the top of a cell with several lines. As wide as
     the widest number (the new cell's), so that the cells line up. */
  .prompt {
    box-sizing: border-box;
    min-width: calc(var(--prompt-chars) * 1ch + 17px);
    padding: 5px 8px;
    text-align: right;
    background: var(--panel-bar);
    border-right: 1px solid var(--border);
    color: var(--text-prompt);
    user-select: none;
  }
  /* Centred by its capitals and baseline, as the input's text (CellInput),
     and as tall. */
  @supports (text-box: trim-both cap alphabetic) {
    .prompt {
      text-box: trim-both cap alphabetic;
      padding: calc((1lh - 1cap) / 2 + 5px) 8px;
    }
  }
  /* Lighter than the input box, so the two read as separate parts. */
  .output,
  .hint {
    margin: 0;
    padding: 5px 10px;
    border-top: 1px solid var(--border);
    background: rgba(255, 255, 255, 0.03);
  }
  .output {
    color: var(--text-code);
  }
  .omitted {
    font-size: 12px;
    color: var(--text-dim);
  }
  /* The keys, set apart by wide spaces, wrapping where they don't fit. */
  .hint {
    display: flex;
    flex-wrap: wrap;
    column-gap: 2.5em;
    font-size: 12px;
    color: var(--text-dim);
  }
  /* The cells after the one being edited, which it may invalidate. */
  .superseded,
  .stale {
    opacity: 0.45;
  }
  .busy {
    opacity: 0.5;
  }
  .paused .screen {
    opacity: 0.45;
    cursor: default;
  }
</style>
