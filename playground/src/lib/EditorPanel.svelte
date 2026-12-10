<script lang="ts">
  import { onMount, tick, type Snippet } from "svelte";
  import Editor from "./Editor.svelte";
  import CompilerInfo from "./CompilerInfo.svelte";
  import { shortVersion, type CompilerInfo as Info, type Diagnostic, type Highlights, type Ident } from "./compiler";
  import type { CompileStatus, EditorModule, TrashedModule } from "./types";
  import { onTabMove, type TabMove } from "./vim";

  interface Props {
    modules: EditorModule[];
    trash: TrashedModule[];
    activeId: number;
    status: CompileStatus;
    // Shown instead of "Checking…" while GHC is starting.
    progress: string | null;
    // Whether GHC is starting, and how much of its download is done (0 to 1;
    // null when there's no measure).
    booting: boolean;
    bootFraction: number | null;
    // GHC's errors and warnings for every module.
    diagnostics: Diagnostic[];
    // The identifiers in each module that typechecked, and what each file
    // held when it was checked.
    idents: Record<string, Ident[]>;
    checkedSources: Record<string, string>;
    // How long GHC took over the last load, in ms, if it was one.
    compiledIn: number | null;
    vimMode: boolean;
    // The compiler in use, for the Info tab; null until known.
    compiler: Info | null;
    // The program's inputs, for the Inputs tab.
    inputs: Snippet;
    // What a module is made of, as GHC parses it, for highlighting.
    highlight: (source: string) => Promise<Highlights>;
    // Files whose paths conflict with an earlier file's (by id, why): they
    // aren't compiled, and are shown as conflicting.
    conflicts: Map<number, string>;
    // Whether GHC is loading the modules: if that doesn't finish, the
    // visitor can stop GHC, which restarts it.
    busy: boolean;
    onstop: () => void;
    onselect: (id: number) => void;
    onadd: () => number;
    onclose: (id: number) => void;
    onrestore: (id: number) => string | null;
    ondelete: (id: number) => void;
    onemptytrash: () => void;
    onrename: (id: number, name: string) => string | null;
    onchange: (id: number, source: string) => void;
    ontogglevim: () => void;
    // What takes the editor's place, if anything: the trash, the inputs or
    // the compiler's info, while open.
    view?: "editor" | "trash" | "inputs" | "info";
  }

  let {
    modules, trash, activeId, status, progress, booting, bootFraction, diagnostics, idents, checkedSources, compiledIn, vimMode, compiler, inputs, highlight, conflicts, busy, onstop,
    onselect, onadd, onclose, onrestore, ondelete, onemptytrash, onrename, onchange, ontogglevim,
    view = $bindable("editor"),
  }: Props = $props();

  let active = $derived(modules.find((m) => m.id === activeId) ?? modules[0]);
  let cursor = $state({ line: 1, col: 1 });
  // GHC's diagnostics name files by path, which is the compiled file's.
  let activeDiagnostics = $derived(conflicts.has(active.id) ? [] : diagnostics.filter((d) => d.file === active.name));
  let activeIdents = $derived.by(() => {
    const source = checkedSources[active.name];
    return conflicts.has(active.id) || source === undefined ? null : { source, list: idents[active.name] ?? [] };
  });

  // The worst problem in a module, for the dot on its tab.
  function worst(module: EditorModule): Diagnostic["severity"] | null {
    if (conflicts.has(module.id)) return null;
    const own = diagnostics.filter((d) => d.file === module.name);
    if (own.some((d) => d.severity === "error")) return "error";
    return own.length > 0 ? "warning" : null;
  }

  function count(n: number, what: string): string {
    return `${n} ${what}${n === 1 ? "" : "s"}`;
  }

  let problems = $derived.by(() => {
    const errors = diagnostics.filter((d) => d.severity === "error").length;
    const warnings = diagnostics.length - errors;
    return [errors && count(errors, "error"), warnings && count(warnings, "warning")].filter(Boolean).join(", ");
  });

  // Renaming a tab in place.
  let renamingId = $state<number | null>(null);
  let draftName = $state("");
  let renameError = $state<string | null>(null);
  let renameInput = $state<HTMLInputElement>();

  async function startRename(id: number) {
    renamingId = id;
    draftName = modules.find((m) => m.id === id)?.name ?? "";
    renameError = null;
    await tick();
    renameInput?.focus();
    renameInput?.setSelectionRange(0, draftName.replace(/\.hs(-boot)?$/, "").length);
  }

  function commitRename() {
    if (renamingId === null) return;
    const error = onrename(renamingId, draftName.trim());
    if (error) {
      renameError = error;
      renameInput?.focus();
    } else {
      renamingId = null;
    }
  }

  function renameKeydown(event: KeyboardEvent) {
    if (event.key === "Enter") commitRename();
    if (event.key === "Escape") renamingId = null;
  }

  function add() {
    startRename(onadd());
  }

  // The editor and the inputs stay mounted underneath what takes their
  // place, so that every module keeps its editor state, and the inputs
  // their subtab.
  let trashShown = $derived(view === "trash" && trash.length > 0);
  let inputsShown = $derived(view === "inputs");
  let infoShown = $derived(view === "info" && compiler !== null);
  let editorShown = $derived(!trashShown && !inputsShown && !infoShown);
  let restoreErrors = $state<Record<number, string>>({});

  // Vim's gt and gT (lib/vim.ts) go through the modules' tabs; the module
  // editor takes the caret when it switches.
  function move(m: TabMove): boolean {
    const n = modules.length;
    const current = modules.findIndex((x) => x.id === active.id);
    const i = "to" in m ? m.to - 1 : (((Math.max(current, 0) + m.by) % n) + n) % n;
    const module = Number.isInteger(i) ? modules[i] : undefined;
    if (!module) return false;
    select(module.id);
    return true;
  }

  onMount(() => onTabMove(move));

  function select(id: number) {
    view = "editor";
    onselect(id);
  }

  function restore(id: number) {
    const error = onrestore(id);
    if (error) {
      restoreErrors[id] = error;
    } else {
      delete restoreErrors[id];
      view = "editor";
    }
  }

  function lineCount(source: string): string {
    const n = source.trimEnd().split("\n").length;
    return n === 1 ? "1 line" : `${n} lines`;
  }

  const statusText: Record<CompileStatus, string> = {
    checking: "Checking…",
    ok: "Compiled",
    failed: "Failed to compile",
    stopped: "Stopped",
  };
</script>

<section class="panel editor-panel" aria-label="Editor">
  <div class="tabs" role="tablist" aria-label="Modules">
    {#each modules as module (module.id)}
      {#if module.id === renamingId}
        <span class="tab active rename">
          {@render fileIcon()}
          <input
            bind:this={renameInput}
            bind:value={draftName}
            onkeydown={renameKeydown}
            onblur={commitRename}
            aria-label="Module file name"
            aria-invalid={renameError !== null}
            size={Math.max(draftName.length, 8)}
            spellcheck="false"
          />
        </span>
      {:else}
        <!-- The whole tab selects the module; the button inside is for the keyboard. -->
        <!-- svelte-ignore a11y_click_events_have_key_events, a11y_no_static_element_interactions -->
        <span
          class="tab-group"
          class:active={editorShown && module.id === active.id}
          class:conflict={conflicts.has(module.id)}
          title={conflicts.has(module.id)
            ? `${conflicts.get(module.id)} It isn't compiled. Double-click to rename.`
            : "Double-click to rename"}
          onclick={() => select(module.id)}
          ondblclick={() => startRename(module.id)}
        >
          <button
            class="tab-name"
            role="tab"
            aria-selected={editorShown && module.id === active.id}
          >
            {@render fileIcon()}
            <!-- One flex item, so that the dot is centred on the name's
                 lowercase letters. -->
            <span class="tab-label">
              {module.name}
              {#if worst(module)}
                <span class="problem-dot {worst(module)}" aria-label="has {worst(module)}s"></span>
              {/if}
            </span>
          </button>
          {#if modules.length > 1}
            <button
              class="close"
              aria-label="Close {module.name}"
              onclick={(event) => (event.stopPropagation(), onclose(module.id))}
              ondblclick={(event) => event.stopPropagation()}
            >×</button>
          {/if}
        </span>
      {/if}
    {/each}
    <button class="tab add" aria-label="Add module" title="Add module" onclick={add}>+</button>
    <span class="tabs-spacer"></span>
    {#if trash.length > 0}
      <button
        class="tab trash-tab"
        class:active={trashShown}
        role="tab"
        aria-selected={trashShown}
        onclick={() => (view = "trash")}
      >
        <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M2.5 4h11M6 4V2.5h4V4M4 4l.7 9.5h6.6L12 4M6.8 6.5v4.5M9.2 6.5v4.5" /></svg>
        <span class="tab-label">Trash</span> <span class="count">{trash.length}</span>
      </button>
    {/if}
    <button
      class="tab inputs-tab"
      class:active={inputsShown}
      role="tab"
      aria-selected={inputsShown}
      title="What runs and the notebook are given: stdin, arguments and environment"
      onclick={() => (view = "inputs")}
    >
      <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M1.8 8h7.4M6.6 5.4 9.2 8l-2.6 2.6M9.8 2.5h2.7a1 1 0 0 1 1 1v9a1 1 0 0 1-1 1H9.8" /></svg>
      <span class="tab-label">Inputs</span>
    </button>
    {#if compiler}
      <button
        class="tab info-tab"
        class:active={infoShown}
        role="tab"
        aria-selected={infoShown}
        title="The compiler and its packages"
        onclick={() => (view = "info")}
      >
        <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round"><circle cx="8" cy="8" r="6.2" /><path d="M8 7.2v4M8 4.8v.1" /></svg>
        <!-- One flex item, so that the version shares the label's baseline. -->
        <span class="tab-label">Info <span class="info-version">{shortVersion(compiler.ghcVersion)}</span></span>
      </button>
    {/if}
  </div>
  {#if renameError}
    <div class="rename-error" role="alert">{renameError}</div>
  {/if}

  <div class="editor-area" class:hidden={!editorShown}>
    <Editor
      docId={active.id}
      doc={active.source}
      name={active.name}
      {highlight}
      diagnostics={activeDiagnostics}
      idents={activeIdents}
      {vimMode}
      {onchange}
      oncursor={(line, col) => (cursor = { line, col })}
    />
  </div>

  <div class="inputs-area" class:hidden={!inputsShown}>
    {@render inputs()}
  </div>

  {#if infoShown && compiler}
    <CompilerInfo {compiler} />
  {/if}

  {#if trashShown}
    <div class="trash">
      <p class="trash-note">Closed modules are kept here, and aren't compiled.</p>
      <ul>
        {#each trash as module (module.id)}
          <li>
            <div class="trashed">
              <span class="trashed-name">{module.name}</span>
              <span class="trashed-size">{lineCount(module.source)}</span>
              <span class="spacer"></span>
              <button class="trash-button" onclick={() => restore(module.id)}>Restore</button>
              <button class="trash-button danger" onclick={() => ondelete(module.id)}>Delete</button>
            </div>
            {#if restoreErrors[module.id]}
              <div class="restore-error" role="alert">{restoreErrors[module.id]}</div>
            {/if}
          </li>
        {/each}
      </ul>
      <button class="trash-button danger empty" onclick={onemptytrash}>Empty trash</button>
    </div>
  {/if}

  <div class="status-bar">
    <span class="status {status}"><span class="dot"></span>{status === "checking" && progress
        ? progress
        : status === "ok" && compiledIn !== null
          ? `Compiled in ${(compiledIn / 1000).toFixed(1)} s`
          : statusText[status]}</span>
    {#if status === "checking" && booting}
      <span class="boot" role="progressbar" aria-label="Starting GHC">
        {#if bootFraction === null}
          <span class="bar indeterminate"></span>
        {:else}
          <span class="bar" style:width="{100 * bootFraction}%"></span>
        {/if}
      </span>
    {/if}
    {#if busy && !booting}
      <button class="stop" title="GHC can't be interrupted, so this restarts it" onclick={onstop}>
        <svg width="9" height="9" viewBox="0 0 10 10" aria-hidden="true"><rect x="1" y="1" width="8" height="8" rx="1" fill="currentColor" /></svg>
        Stop GHC
      </button>
    {/if}
    {#if status !== "checking" && problems}
      <span class="problems">{problems}</span>
    {/if}
    <span class="spacer"></span>
    {#if editorShown}
      <span>Ln {cursor.line}, Col {cursor.col}</span>
    {/if}
    <button class="vim-toggle" aria-pressed={vimMode} onclick={ontogglevim}>Vim</button>
  </div>
</section>

{#snippet fileIcon()}
  <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round"><path d="M3.8 1.8h5.4l3 3v9.4H3.8zM9.2 1.8v3h3" /></svg>
{/snippet}

<style>
  /* A module's tab: its name and its close button. It is styled here
     rather than by the shared .tab rules, since the whole group, not the
     name alone, is what hovers and selects. */
  .tab-group {
    flex-shrink: 0;
    display: flex;
    align-items: center;
    color: var(--text-dim);
    cursor: pointer;
  }
  .tab-group:hover:not(.active) {
    color: var(--text-bright);
    background: var(--tab-hover);
  }
  .tab-group.active {
    color: var(--text-bright);
    background: var(--panel);
    box-shadow: inset 0 -2px var(--accent-dim);
    cursor: default;
  }
  .tab-name {
    align-self: stretch;
    display: flex;
    align-items: center;
    gap: 6px;
    border: none;
    background: transparent;
    color: inherit;
    font-size: 13px;
    padding: 0 14px;
    white-space: nowrap;
    cursor: inherit;
  }
  /* A file left out for its path: its name in red, underlined like an
     error. */
  .tab-group.conflict .tab-name > span {
    color: var(--error);
    text-decoration: underline wavy;
    text-decoration-skip-ink: none;
    text-underline-offset: 3px;
  }
  .problem-dot {
    display: inline-block;
    width: 7px;
    height: 7px;
    margin-left: 8px;
    border-radius: 50%;
    /* Centred on the lowercase letters, whatever the font. */
    vertical-align: middle;
  }
  .problem-dot.error {
    background: var(--error);
  }
  .problem-dot.warning {
    background: var(--warning);
  }
  .tab-group:has(.close) .tab-name {
    padding-right: 4px;
  }
  .close {
    border: none;
    background: transparent;
    font: inherit;
    font-size: 13px;
    line-height: 1;
    color: var(--text-faint);
    margin-right: 10px;
    padding: 2px 4px;
    border-radius: 3px;
    cursor: pointer;
  }
  .close:hover {
    color: var(--text-bright);
    background: rgba(255, 255, 255, 0.08);
  }
  .tab.add {
    font-size: 16px;
  }
  /* Trash, Inputs and Info sit at the right end. */
  .tabs-spacer {
    flex-grow: 1;
  }
  .trash-tab,
  .inputs-tab,
  .info-tab {
    gap: 6px;
  }
  /* No line height of its own: the label's sets the line, so that a
     monospace font that reaches further below the baseline doesn't make the
     line taller, which would move the label off the other tabs' baseline. */
  .info-version {
    line-height: 0;
    margin-left: 2px;
    font-family: var(--font-mono);
    font-size: 12px;
    color: var(--text-faint);
  }
  .info-tab.active .info-version {
    color: var(--text-dim);
  }
  .count {
    font-size: 11px;
    line-height: 16px;
    padding: 0 6px;
    border-radius: 999px;
    background: rgba(255, 255, 255, 0.08);
  }

  .editor-area {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .inputs-area {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  .editor-area.hidden,
  .inputs-area.hidden {
    display: none;
  }
  .trash {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 16px;
    display: flex;
    flex-direction: column;
    align-items: flex-start;
    gap: 12px;
  }
  .trash-note {
    margin: 0;
    font-size: 13px;
    color: var(--text-dim);
  }
  .trash ul {
    align-self: stretch;
    margin: 0;
    padding: 0;
    list-style: none;
    border: 1px solid var(--border);
    border-radius: 6px;
  }
  .trash li + li {
    border-top: 1px solid var(--border);
  }
  .trashed {
    display: flex;
    align-items: center;
    gap: 12px;
    padding: 8px 8px 8px 14px;
  }
  .trashed-name {
    font-family: var(--font-mono);
    font-size: 13px;
    color: var(--text-bright);
  }
  .trashed-size {
    font-size: 12px;
    color: var(--text-faint);
  }
  .trash-button {
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
    font-size: 12px;
    padding: 4px 10px;
    border-radius: 4px;
    cursor: pointer;
  }
  .trash-button:hover {
    color: var(--text-bright);
    background: var(--tab-hover);
  }
  .trash-button.danger:hover {
    color: var(--error);
    border-color: rgba(242, 139, 130, 0.4);
  }
  .restore-error {
    padding: 0 14px 8px;
    font-size: 12px;
    color: var(--error);
  }
  .rename {
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .rename input {
    font: inherit;
    font-size: 13px;
    color: var(--text-bright);
    background: rgba(0, 0, 0, 0.3);
    border: 1px solid var(--accent-dim);
    border-radius: 3px;
    padding: 2px 6px;
    outline: none;
  }
  .rename input[aria-invalid="true"] {
    border-color: var(--error);
  }
  .rename-error {
    padding: 6px 14px;
    font-size: 12px;
    color: var(--error);
    background: rgba(242, 139, 130, 0.06);
    border-bottom: 1px solid var(--border);
  }

  .status-bar {
    height: 28px;
    flex-shrink: 0;
    padding: 0 6px 0 14px;
    display: flex;
    align-items: center;
    gap: 16px;
    border-top: 1px solid var(--border);
    font-size: 12px;
    color: var(--text-dim);
    white-space: nowrap;
    overflow: hidden;
  }
  .spacer {
    flex-grow: 1;
  }
  .status {
    display: flex;
    align-items: center;
    gap: 6px;
  }
  .dot {
    width: 7px;
    height: 7px;
    border-radius: 50%;
    background: var(--text-faint);
  }
  .boot {
    width: 120px;
    height: 4px;
    flex-shrink: 0;
    border-radius: 2px;
    background: var(--border);
    overflow: hidden;
  }
  .bar {
    display: block;
    height: 100%;
    background: var(--accent);
    transition: width 0.2s;
  }
  .bar.indeterminate {
    width: 30%;
    animation: slide 1.2s ease-in-out infinite;
  }
  @keyframes slide {
    from {
      transform: translateX(-100%);
    }
    to {
      transform: translateX(340%);
    }
  }
  .status.ok .dot {
    background: var(--success);
  }
  .status.failed {
    color: var(--error);
  }
  .status.failed .dot {
    background: var(--error);
  }
  .stop {
    display: flex;
    align-items: center;
    gap: 6px;
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
    font-size: 12px;
    padding: 1px 8px;
    border-radius: 4px;
    cursor: pointer;
  }
  .stop:hover {
    color: var(--error);
    border-color: rgba(242, 139, 130, 0.4);
  }
  .vim-toggle {
    border: 1px solid transparent;
    background: transparent;
    color: var(--text-dim);
    font-size: 12px;
    padding: 2px 8px;
    border-radius: 4px;
    cursor: pointer;
  }
  .vim-toggle:hover {
    color: var(--text-bright);
  }
  .vim-toggle[aria-pressed="true"] {
    color: var(--text-bright);
    border-color: var(--accent-dim);
    background: rgba(171, 163, 207, 0.12);
  }
</style>
