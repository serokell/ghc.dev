<script lang="ts">
  import { codeUrl, splitCodes } from "./error-codes";
  import type { FlagStates, LoadResult, RunOutput, RunResult } from "./compiler";
  import { isDumpFlag, isTrace } from "./ghc-flags";
  import DumpFlags from "./DumpFlags.svelte";
  import type { Snippet } from "svelte";
  import OutputView from "./OutputView.svelte";
  import type { OutputTab } from "./types";

  interface Props {
    result: LoadResult | null;
    // The last run's result, if it is of the program as it is, with the
    // inputs as they are; else null, and a Run button is shown.
    runResult: RunResult | null;
    // Show Main.hs and the Inputs tab, for the links under the Run button;
    // null while shown (or for Main.hs, if there is none).
    onshowmain: (() => void) | null;
    onshowinputs: (() => void) | null;
    // The output of the run in progress so far, once it has printed
    // something. Until then, the last run's output is shown, dimmed.
    runOutput: RunOutput | null;
    running: boolean;
    // Whether the run waits for the modules to be checked.
    waiting: boolean;
    // The tab the visitor picked. While it is unavailable (say, the Core
    // dump of a module that fails to type check), Messages is shown instead,
    // and the picked tab comes back as soon as it is available again.
    picked: OutputTab;
    // The notebook, from the first successful load on. It stays mounted
    // while another tab is shown, so that it keeps its cells.
    notebook?: Snippet;
    onrun: () => void;
    // Interrupts the program while it runs, or cancels it while it waits.
    oninterrupt: () => void;
    // The flags of every load, whose dumps are the Dumps tab's tabs; the
    // flags its Flags page shows, until applied; and applying them, which
    // compiles again.
    flags: string[];
    draftFlags: string[];
    onapply: (flags: string[]) => void;
    // Which flags the picked ones turn on or off, as GHC parses them.
    flagStates: (selected: string[]) => Promise<FlagStates>;
    // The file that the editor shows, whose dumps the Dumps tab shows.
    file: string | null;
  }

  let {
    result, runResult, onshowmain, onshowinputs, runOutput, running, waiting, picked = $bindable(), notebook, onrun, oninterrupt,
    flags, draftFlags = $bindable(), onapply, flagStates, file,
  }: Props = $props();

  let fileDumps = $derived((file !== null && result?.dumps[file]) || {});

  // A tab for each dump flag, in the order of the pipeline.
  let dumpTabs = $derived(flags.filter(isDumpFlag) as `-ddump-${string}`[]);
  // Named as the file that -ddump-to-file writes: the module's path without
  // .hs, and the flag without its -d (Main.dump-tc-trace).
  function dumpFileName(flag: string): string {
    const suffix = flag.replace(/^-d/, "");
    return file?.endsWith(".hs") ? `${file.slice(0, -".hs".length)}.${suffix}` : suffix;
  }

  // The dumps' tabs are as wide as the widest name, at least: the end of a
  // name says which dump it is. Measured when the names change, and once
  // the fonts are there.
  let dumpTabsElement = $state<HTMLElement>();
  let nameWidth = $state(0);
  $effect(() => {
    const element = dumpTabsElement;
    void dumpTabs;
    void file;
    if (!element) return;
    const measure = () => {
      const range = document.createRange();
      nameWidth = Math.max(0, ...[...element.querySelectorAll(".name")].map((name) => {
        range.selectNodeContents(name);
        return Math.ceil(range.getBoundingClientRect().width);
      }));
    };
    measure();
    document.fonts.ready.then(measure);
  });

  function available(tab: OutputTab): boolean {
    if (tab === "messages") return true;
    if (tab === "run") return result?.ok ?? false;
    if (tab === "notebook") return notebook !== undefined;
    if (tab === "flags") return true;
    return dumpTabs.includes(tab) && fileDumps[tab] !== undefined;
  }

  // The dump that the Dumps tab opens: the one picked last.
  let lastDump = $state<OutputTab>("-ddump-simpl");
  function pickDump(tab: OutputTab) {
    picked = tab;
    lastDump = tab;
  }
  // The Dumps tab opens the last dump picked, or else the latest one there
  // is, but not a trace, which is long, and there even when its stage
  // failed; or else the Flags page.
  let dumpToOpen = $derived<OutputTab>(
    available(lastDump)
      ? lastDump
      : ([...dumpTabs].reverse().find((f) => !isTrace(f) && available(f)) ?? dumpTabs.find(available) ?? "flags"),
  );

  let shown = $derived(available(picked) ? picked : "messages");
  let showingDump = $derived(shown !== "run" && shown !== "notebook" && shown !== "messages");
  let failed = $derived(result !== null && !result.ok);
  let shownRun = $derived(runOutput ?? runResult);
  let dimmed = $derived(running && runOutput === null);
</script>

<section class="panel output-panel" aria-label="Output">
  <div class="tabs" role="tablist" aria-label="Output">
    <button
      class="tab"
      class:active={shown === "run"}
      role="tab"
      aria-selected={shown === "run"}
      disabled={!available("run")}
      title={available("run") ? undefined : "Available once every module compiles"}
      onclick={() => (picked = "run")}
    >
      <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M5 3.2v9.6l7.5-4.8z" /></svg>
      <span class="tab-label">Run</span>
    </button>
    <button
      class="tab"
      class:active={shown === "notebook"}
      role="tab"
      aria-selected={shown === "notebook"}
      disabled={!available("notebook")}
      title={available("notebook") ? undefined : "Available once every module compiles"}
      onclick={() => (picked = "notebook")}
    >
      <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><rect x="1.8" y="2.8" width="12.4" height="10.4" rx="1.2" /><path d="M4.6 6.2 6.8 8l-2.2 1.8M8.6 10h2.8" /></svg>
      <span class="tab-label">Notebook</span>
    </button>
    <button
      class="tab"
      class:active={shown === "messages"}
      role="tab"
      aria-selected={shown === "messages"}
      onclick={() => (picked = "messages")}
    >
      <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M2.5 3.2h11v7.6H7.2l-3 2.4v-2.4H2.5z" /></svg>
      <!-- One flex item, so that the dot is centred on the lowercase
           letters. -->
      <span class="tab-label">Messages{#if failed}<span class="failed-dot" aria-label="failed to compile"></span>{/if}</span>
    </button>
    <button
      class="tab"
      class:active={showingDump}
      role="tab"
      aria-selected={showingDump}
      onclick={() => pickDump(dumpToOpen)}
    >
      <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M8 2.2 14 5.2 8 8.2 2 5.2zM2 8.2l6 3 6-3M2 11.2l6 3 6-3" /></svg>
      <span class="tab-label">Dumps</span>
    </button>
  </div>
  {#if showingDump}
    <div class="tabs subtabs" role="tablist" aria-label="Dumps">
      <div class="dump-tabs" bind:this={dumpTabsElement} style:--name-width="{nameWidth}px">
      {#each dumpTabs as flag (flag)}
        <button
          class="tab dump"
          class:active={shown === flag}
          role="tab"
          aria-selected={shown === flag}
          disabled={!available(flag)}
          title={flag}
          onclick={() => pickDump(flag)}
        >
          <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round" stroke-linecap="round"><path d="M3.8 1.8h5.4l3 3v9.4H3.8zM9.2 1.8v3h3M6 8.2h4M6 10.9h4" /></svg>
          <span class="name"><bdi>{dumpFileName(flag)}</bdi></span>
        </button>
      {/each}
      </div>
      <button
        class="tab flags-tab"
        class:active={shown === "flags"}
        role="tab"
        aria-selected={shown === "flags"}
        onclick={() => pickDump("flags")}
      >
        <span class="line">
          <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"><path d="M2.5 4.5h11M2.5 11.5h11" /><circle cx="6" cy="4.5" r="1.6" fill="var(--panel)" /><circle cx="10.5" cy="11.5" r="1.6" fill="var(--panel)" /></svg>
          <span class="tab-label">Flags</span>
        </span>
      </button>
    </div>
  {/if}

  {#if notebook}
    <div class="notebook-tab" class:hidden={shown !== "notebook"}>
      {@render notebook()}
    </div>
  {/if}

  {#if shown === "flags"}
    <DumpFlags applied={flags} bind:draft={draftFlags} {onapply} {flagStates} />
  {/if}

  <div class="body" class:hidden={shown === "notebook" || shown === "flags"}>
    {#if shown === "run"}
      {#if !result?.hasMain}
        <p class="note">There is no <code>main</code> to run. Define <code>main</code> in module <code>Main</code>, or use the Notebook tab.</p>
      {:else}
        <!-- stdout takes the space that stderr leaves, and stderr takes as
             much as it needs, up to half: a fair split when both overflow. -->
        <div class="streams">
          <section class="stream stdout">
            <!-- Named only to tell it from stderr. -->
            {#if shownRun?.stderr}<div class="label">stdout</div>{/if}
            {#if !running && !runResult}
              <div class="box locked">
                <button class="run" onclick={onrun}>
                  <svg width="12" height="12" viewBox="0 0 12 12" aria-hidden="true"><path d="M2 1.5v9l8-4.5z" fill="currentColor" /></svg>
                  Run
                </button>
                <p class="note">
                  Run {#snippet mainCode()}<code>main</code>{/snippet}{@render link(mainCode, onshowmain)} with the supplied
                  {#snippet inputsText()}inputs{/snippet}{@render link(inputsText, onshowinputs)}
                </p>
              </div>
            {:else}
              <div class="box output" class:stale={dimmed}>
                <OutputView text={shownRun?.stdout ?? ""} label="stdout" />
              </div>
            {/if}
          </section>
          {#if shownRun?.stderr}
            <section class="stream">
              <div class="label">stderr</div>
              <div class="box output stderr" class:stale={dimmed}>
                <OutputView text={shownRun.stderr} fit label="stderr" />
              </div>
            </section>
          {/if}
        </div>
        <div class="note">
          {#if waiting}
            Waiting for the modules to compile… <button class="interrupt" onclick={oninterrupt}>Cancel</button>
          {:else if running}
            Running… <button class="interrupt" onclick={oninterrupt}>Interrupt</button>
          {:else if runResult}
            Exited with code {runResult.exitCode} in {(runResult.ms / 1000).toFixed(2)} s
            <button class="interrupt" onclick={onrun}>Run again</button>
          {/if}
          {#if shownRun && shownRun.omitted > 0}
            {shownRun.omitted.toLocaleString("en")} characters discarded
          {/if}
        </div>
      {/if}
    {:else if shown === "messages"}
      {#if result}
        <pre class="mono box messages">{#each splitCodes(result.messages) as piece}{#if piece.code}<a class="code" href={codeUrl(piece.code)} target="_blank" rel="noopener">{piece.text}</a>{:else}{piece.text}{/if}{/each}</pre>
        {#if failed}
          <p class="note">
            Dumps are available for the stages that GHC got through.
            Run and the notebook work again once every module compiles.
          </p>
        {/if}
      {:else}
        <p class="note">Compiling…</p>
      {/if}
    {:else if showingDump && shown !== "flags" && result}
      <pre class="mono box dump-text">{fileDumps[shown]}</pre>
    {/if}
  </div>
</section>

{#snippet link(text: Snippet, onclick: (() => void) | null)}
  {#if onclick}
    <button class="link" {onclick}>{@render text()}</button>
  {:else}
    {@render text()}
  {/if}
{/snippet}

<style>
  /* As in the notebook; Run again too. */
  .interrupt {
    margin: 0 8px;
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
    font-size: 12px;
    padding: 2px 10px;
    border-radius: 4px;
    cursor: pointer;
  }
  .interrupt:hover {
    color: var(--text-bright);
    background: var(--tab-hover);
  }
  .notebook-tab {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  /* More specific than .body and .notebook-tab, which set display. */
  .output-panel .hidden {
    display: none;
  }
  .tabs:not(.subtabs) .tab {
    gap: 6px;
  }
  /* Sits under the selected Dumps tab, so it takes the panel's colour.
     The dumps' tabs in a grid, in as many rows as they need, rather than
     in a row that scrolls; the Flags tab at its right, as tall as it is. */
  .subtabs {
    height: auto;
    display: grid;
    grid-template-columns: 1fr auto;
    background: var(--panel);
    overflow: visible;
  }
  .dump-tabs {
    min-width: 0;
    overflow: clip;
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(min(100%, max(var(--name-width) + 39px, 140px)), 1fr));
  }
  /* The selected tab, and the one under the pointer, as the Flags page's
     chips: a rounded fill, inset from the cell, so that it reads in a grid
     of tabs, as an underline doesn't. */
  .subtabs .tab {
    position: relative;
    isolation: isolate;
  }
  .subtabs .tab::before {
    content: "";
    position: absolute;
    z-index: -1;
    inset: 3px;
    border: 1px solid transparent;
    border-radius: 6px;
  }
  .subtabs .tab:hover:not(:disabled):not(.active),
  .subtabs .tab.active {
    background: transparent;
    box-shadow: none;
  }
  .subtabs .tab:hover:not(:disabled):not(.active)::before {
    background: var(--tab-hover);
  }
  .subtabs .tab.active::before {
    border-color: var(--accent);
    background: color-mix(in srgb, var(--accent) 22%, transparent);
  }
  /* The Flags tab is as tall as the grid: its fill is on the first row. */
  .flags-tab::before {
    bottom: auto;
    height: 26px;
  }
  /* The padding, the icon and the gap are the 39px added to the name's
     width above. */
  .tab.dump {
    height: 32px;
    min-width: 0;
    padding: 0 10px;
    gap: 6px;
    font-size: 12px;
  }
  /* The grid clips the divider before the first column of each row. */
  .tab.dump::after {
    content: "";
    position: absolute;
    inset: 0 100% 0 auto;
    width: 1px;
    background: var(--tab-divider);
  }
  .tab.dump svg {
    flex-shrink: 0;
  }
  /* A name wider than the panel loses its start, not its end, which says
     which dump it is: an ellipsis at the start (right to left, the name
     itself still left to right). Clipped at the sides only: trimmed to its
     capitals and baseline, the text's box would clip the descenders. */
  .tab.dump .name {
    min-width: 0;
    direction: rtl;
    overflow-x: clip;
    text-overflow: ellipsis;
  }
  /* Centred by its capitals and baseline, as the eye centres it, where the
     browser can trim the text to them: a font's box has more room below
     the baseline (for descenders) than above the capitals. */
  @supports (text-box: trim-both cap alphabetic) {
    .tab.dump .name {
      text-box: trim-both cap alphabetic;
    }
  }
  /* The one tab that is always there: its label on the first row. */
  .flags-tab {
    align-items: flex-start;
    font-size: 12px;
    border-left: 1px solid var(--tab-divider);
  }
  .flags-tab .line {
    height: 32px;
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .failed-dot {
    display: inline-block;
    width: 7px;
    height: 7px;
    margin-left: 8px;
    border-radius: 50%;
    background: var(--error);
    /* Centred on the lowercase letters, whatever the font. */
    vertical-align: middle;
  }

  .body {
    flex: 1;
    min-height: 0;
    padding: 14px 16px;
    display: flex;
    flex-direction: column;
    gap: 8px;
    overflow: auto;
  }
  .label {
    font-size: 11px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--text-dim);
  }
  .label:not(:first-child) {
    margin-top: 8px;
  }
  .box {
    margin: 0;
    padding: 8px 12px;
    background: rgba(0, 0, 0, 0.25);
    border-radius: 4px;
    color: var(--text-bright);
    white-space: pre-wrap;
    overflow-wrap: anywhere;
  }
  /* stdout fills the panel; OutputView scrolls within it. */
  .streams {
    flex: 1 1 0;
    min-height: 200px;
    display: flex;
    flex-direction: column;
    gap: 16px;
  }
  .stream {
    min-height: 0;
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .stream.stdout {
    flex: 1 1 0;
  }
  /* Half of the streams' space, less half the gap between them. */
  .stream:not(.stdout) {
    flex: 0 1 auto;
    max-height: calc(50% - 8px);
  }
  .output {
    flex: 1 1 auto;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .messages,
  .dump-text {
    flex-grow: 1;
    color: var(--text-code);
  }
  .locked {
    flex-grow: 1;
    display: flex;
    flex-direction: column;
    align-items: center;
    justify-content: center;
    gap: 12px;
    text-align: center;
  }
  .run {
    height: 36px;
    padding: 0 16px;
    border: none;
    border-radius: 6px;
    background-color: var(--button);
    background-image: var(--button-light);
    color: var(--button-ink);
    font-size: 14px;
    font-weight: 600;
    display: inline-flex;
    align-items: center;
    gap: 8px;
    cursor: pointer;
  }
  .run:hover {
    background-image: var(--button-light-hover);
  }
  .run:focus-visible {
    outline-offset: 2px;
  }
  .stderr {
    color: var(--error);
  }
  .stale {
    opacity: 0.5;
  }
  /* A link to a tab, in a note. */
  .link {
    padding: 0;
    border: none;
    background: none;
    font: inherit;
    color: inherit;
    cursor: pointer;
    text-decoration: underline;
    text-decoration-color: var(--text-faint);
    text-underline-offset: 3px;
  }
  .link:hover {
    color: var(--text-bright);
    text-decoration-color: currentColor;
  }
  /* An error code, linked to its page at errors.haskell.org. */
  .code {
    color: inherit;
    text-decoration: underline;
    text-decoration-color: var(--text-faint);
    text-underline-offset: 3px;
  }
  .code:hover {
    color: var(--text-bright);
    text-decoration-color: currentColor;
  }
  .note {
    margin: 0;
    font-size: 12px;
    line-height: 1.6;
    color: var(--text-dim);
  }
  .note code {
    font-size: 12px;
  }
</style>
