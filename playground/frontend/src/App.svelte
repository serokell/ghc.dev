<script lang="ts">
  import { untrack } from "svelte";
  import { compilerLabel, isHaskellFile, moduleName, modulePath, newFileText, normalizePath, offsetOf, pathConflicts, type Compiler, type Inputs } from "./lib/compiler";
  import { Checker } from "./lib/checker.svelte";
  import { Runner } from "./lib/runner.svelte";
  import { parseArgs, parseEnv } from "./lib/inputs";
  import { WorkerCompiler } from "./lib/worker-client.svelte";
  import * as storage from "./lib/storage";
  import { defaultFlags, normalizeFlags, offeredFlags } from "./lib/ghc-flags";
  import { encode, fromFile, toFile, type Shared } from "./lib/permalink";
  import type { EditorModule, OutputTab, TrashedModule } from "./lib/types";
  import EditorPanel from "./lib/EditorPanel.svelte";
  import OutputPanel from "./lib/OutputPanel.svelte";
  import Notebook from "./lib/Notebook.svelte";
  import InputsPanel from "./lib/InputsPanel.svelte";
  import CompilerPicker from "./lib/CompilerPicker.svelte";
  import ProjectButtons from "./lib/ProjectButtons.svelte";
  import LayoutSwitch from "./lib/LayoutSwitch.svelte";

  interface Props {
    // The state from the link that opened the page, if any.
    shared: Shared | null;
    // Why the link that opened the page couldn't be read.
    linkError: string | null;
  }

  // Read once: they are where the page starts.
  const props: Props = $props();
  // The commit the page was built from, which Nix passes in (flake.nix).
  const commit: string = import.meta.env.VITE_COMMIT ?? "dev";
  const { shared, linkError } = untrack(() => props);


  const example = [
    {
      name: "Main.hs",
      source: `module Main where

import Shapes

main :: IO ()
main = do
  name <- getLine
  putStrLn ("Hello, " ++ name ++ "!")
  print (map area shapes)
  print (sum (map area shapes))
`,
    },
    {
      name: "Shapes.hs",
      source: `module Shapes (Shape (..), area, shapes) where

data Shape = Circle Double | Rect Double Double

area :: Shape -> Double
area (Circle r) = pi * r * r
area (Rect w h) = w * h

shapes :: [Shape]
shapes = [Circle 1, Rect 2 3]
`,
    },
  ];

  const saved = storage.load();
  // The compiler that the link asks for, or else the one picked last.
  const compiler: Compiler = new WorkerCompiler(
    new URL("./", document.baseURI),
    shared?.compiler ?? saved.compiler ?? null,
  );
  let nextId = 0;
  // A link replaces the modules, and the ones it replaces go to the trash,
  // so that opening a link never loses work. Those the link has as well
  // don't.
  const replaced = shared
    ? (saved.modules ?? [])
        .map(({ name, source }, index) => ({ name, source, index }))
        .filter((m) => !shared.modules.some((s) => s.name === m.name && s.source === m.source))
    : [];
  let modules = $state<EditorModule[]>(
    (shared?.modules ?? (saved.modules?.length ? saved.modules : example)).map(({ name, source }) => ({
      id: nextId++,
      name,
      source,
    })),
  );
  let trash = $state<TrashedModule[]>(
    [...replaced, ...(saved.trash ?? [])].map(({ name, source, index }) => ({ id: nextId++, name, source, index })),
  );
  let activeId = $state(0);
  // What takes the editor's place, if anything (EditorPanel).
  let editorView = $state<"editor" | "trash" | "inputs" | "info">("editor");
  // Module Main's file, and whether it is in the editor, in view.
  let main = $derived(modules.find((m) => moduleName(m.name) === "Main"));
  let mainShown = $derived(
    main !== undefined &&
      (modules.find((m) => m.id === activeId) ?? modules[0]) === main &&
      (editorView === "editor" || (editorView === "trash" && trash.length === 0)),
  );

  // A Haskell file's path and its module's name are kept in step, both
  // ways, as GHC's parser reads the module's header: renaming the file
  // renames the module in the header, and renaming the module in the
  // header renames the file. Only a file whose path spells a module's name
  // (Data/Shape.hs) is kept in step; one whose path doesn't (data/shape.hs,
  // main.hs) and its header are left alone, both ways, and so is a header
  // that doesn't parse. `synced` is each file's text when it was last
  // brought in step. `renaming` has, for each file whose header is being
  // renamed, the renaming; a check waits for them all.
  const synced = new Map<number, string>(modules.map((m) => [m.id, m.source]));
  const renaming = new Map<number, Promise<void>>();

  // Files are told apart by id, not by path: two tabs may have the same
  // path, or paths that conflict, and then the first is compiled and run
  // and the others are left out, and shown as conflicting (by id, why).
  let conflicts = $derived(
    new Map([...pathConflicts(modules.map((m) => m.name))].map(([i, why]) => [modules[i].id, why])),
  );

  // Header to path: files whose text changed since they were in step take
  // the path their header names, even if another file has it.
  // A file renamed or edited while GHC parses its header is left for the
  // next check.
  async function syncPaths() {
    await Promise.all(renaming.values());
    for (const module of [...modules]) {
      const { name, source } = module;
      if (moduleName(name) === null || renaming.has(module.id) || synced.get(module.id) === source) continue;
      const header = await compiler.header(source);
      synced.set(module.id, source);
      if (module.name !== name || module.source !== source || renaming.has(module.id) || !header.ok || !header.module) continue;
      const path = modulePath(header.module.name, name);
      if (path !== name) module.name = path;
    }
  }

  // Path to header: the module in the header takes the file's new name.
  // A later renaming of the same file takes the place of this one.
  function renameInHeader(module: EditorModule) {
    const renamed: Promise<void> = headerTakesName(module, module.name).finally(() => {
      if (renaming.get(module.id) === renamed) renaming.delete(module.id);
    });
    renaming.set(module.id, renamed);
  }

  // The text may change while GHC parses it, and then it is parsed again.
  async function headerTakesName(module: EditorModule, name: string) {
    for (;;) {
      const source = module.source;
      const header = await compiler.header(source);
      if (module.name !== name) return;
      if (module.source !== source) continue;
      const target = moduleName(name);
      if (header.ok && header.module && target !== null && header.module.name !== target) {
        const { start, end } = header.module;
        module.source = source.slice(0, offsetOf(source, start)) + target + source.slice(offsetOf(source, end));
      }
      synced.set(module.id, module.source);
      return;
    }
  }
  let stdin = $state(shared?.stdin ?? saved.stdin ?? "World");
  // The arguments and the environment, as typed (lib/inputs.ts).
  let argsText = $state(shared ? shared.args : (saved.args ?? ""));
  let envText = $state(shared ? shared.env : (saved.env ?? ""));
  let inputs = $derived<Inputs>({ stdin, args: parseArgs(argsText), env: parseEnv(envText).env });
  // The notebook's cells, as typed, for snapshots and local storage.
  let notebookCells = $state<string[]>(shared?.notebook ?? saved.notebook ?? []);
  let vimMode = $state(saved.vim ?? false);
  // Which panels are shown (LayoutSwitch).
  let layout = $state<storage.Layout>(
    saved.layout === "editor" || saved.layout === "output" ? saved.layout : "both",
  );
  // The flags of every load (-ddump-*, -dsuppress-*): each dump is a tab of
  // the Dumps tab. The draft is what its Flags page shows, until applied.
  const savedFlags = normalizeFlags(shared?.flags ?? (Array.isArray(saved.flags) ? saved.flags : defaultFlags));
  let ghcFlags = $state<string[]>(savedFlags);
  let draftFlags = $state<string[]>([...savedFlags]);

  function applyFlags(flags: string[]) {
    ghcFlags = normalizeFlags(flags);
    draftFlags = [...ghcFlags];
    checker.now();
  }

  $effect(() => {
    storage.save({
      modules: modules.map(({ name, source }) => ({ name, source })),
      trash: trash.map(({ name, source, index }) => ({ name, source, index })),
      stdin,
      args: argsText,
      env: envText,
      notebook: notebookCells,
      vim: vimMode,
      compiler: compiler.current?.id ?? saved.compiler ?? null,
      flags: ghcFlags,
      layout,
    });
  });

  let manualLink = $state("");

  // Sharing: a link with every input (the modules, the Inputs tab, the
  // notebook's cells and the flags), copied to the clipboard. If copying fails,
  // show the link below the header.
  // A note next to the button: the outcome of sharing, which fades, or why
  // the link that opened the page couldn't be read, which stays.
  let shareNote = $state<string | null>(linkError);
  let shareNoteError = $state(linkError !== null);
  let shareNoteTimer: ReturnType<typeof setTimeout> | undefined;

  function note(text: string) {
    shareNote = text;
    shareNoteError = false;
    clearTimeout(shareNoteTimer);
    shareNoteTimer = setTimeout(() => (shareNote = null), 4000);
  }

  // Every input, as a link or a file has it. Only once the compiler is
  // known: the buttons wait for it.
  function snapshot(): Shared {
    return {
      modules: modules.map(({ name, source }) => ({ name, source })),
      stdin,
      notebook: notebookCells,
      compiler: compiler.current!.id,
      args: argsText,
      env: envText,
      flags: ghcFlags,
    };
  }

  // Saving: the same state as a JSON snapshot, to download.
  // Keep the URL until the next save or until the document unloads.
  let snapshotUrl: string | null = null;

  function save() {
    if (snapshotUrl) URL.revokeObjectURL(snapshotUrl);
    snapshotUrl = URL.createObjectURL(new Blob([toFile(snapshot())], { type: "application/json" }));
    Object.assign(document.createElement("a"), { href: snapshotUrl, download: "playground.json" }).click();
  }

  // Loading a JSON snapshot opens it as a link would: the page opens again
  // with it, and the files it replaces go to the trash.
  async function load(file: File) {
    const loaded = fromFile(await file.text());
    if (loaded instanceof Error) {
      note(loaded.message);
      shareNoteError = true;
      return;
    }
    const fragment = await encode(loaded);
    // Opening a link only changes the fragment, which reloads the page;
    // the same fragment wouldn't, so then it is reloaded here.
    if (location.hash === `#${fragment}`) location.reload();
    else location.hash = fragment;
  }

  async function link(): Promise<string> {
    return `${location.origin}${location.pathname}${location.search}#${await encode(snapshot())}`;
  }

  // For the menu: how long the link is, and how big the snapshot.
  async function sizes() {
    return { link: (await link()).length, snapshot: new Blob([toFile(snapshot())]).size };
  }

  async function share() {
    const url = await link();
    try {
      await navigator.clipboard.writeText(url);
      note("Link copied");
    } catch {
      manualLink = url;
    }
  }

  // A link that asks for a compiler that isn't on offer opens with the
  // default one, and says so.
  $effect(() => {
    if (compiler.current && compiler.missing !== null && compiler.missing === shared?.compiler) {
      untrack(() => {
        shareNote = `The link asks for a compiler that the playground no longer offers (${compiler.missing}). It opened with ${compilerLabel(compiler.current!)}.`;
        shareNoteError = true;
      });
    }
  });

  // Switching compilers starts the new one with nothing loaded: the
  // modules are checked again, and with that the program runs again and
  // the notebook's cells are evaluated again.
  function selectCompiler(id: string) {
    compiler.select(id);
    checker.forget();
    checker.schedule();
  }

  const checker = new Checker(compiler, syncPaths, () => ({
    modules: modules.filter((m) => !conflicts.has(m.id)).map(({ name, source }) => ({ name, source })),
    flags: [...ghcFlags],
  }));
  const scheduleCheck = () => checker.schedule();
  let result = $derived(checker.result);

  // The selected tab belongs to this visit. Keep it across reloads
  // without changing the saved project or its shared URL.
  function initialOutputTab(): OutputTab {
    const tab: OutputTab | undefined = history.state?.outputTab;
    if (!tab || tab === "run") return "run";
    if (tab === "notebook" || tab === "messages" || tab === "flags") return tab;
    return savedFlags.includes(tab) ? tab : "flags";
  }

  let outputTab = $state<OutputTab>(initialOutputTab());
  $effect(() => {
    if (outputTab !== (history.state?.outputTab ?? "run")) {
      history.replaceState({ ...history.state, outputTab }, "");
    }
  });

  const runner = new Runner(compiler, checker, () => inputs);

  // The output's links to the editor (Main, Inputs) show it if it is hidden.
  function showEditor() {
    if (layout === "output") layout = "both";
  }

  function run() {
    outputTab = "run";
    runner.run();
  }

  // Modules.
  function changeSource(id: number, source: string) {
    const module = modules.find((m) => m.id === id);
    if (module && module.source !== source) {
      module.source = source;
      scheduleCheck();
    }
  }

  function addModule(): number {
    let n = 1;
    while (modules.some((m) => m.name === `Module${n}.hs`)) n++;
    const id = nextId++;
    modules.push({ id, name: `Module${n}.hs`, source: newFileText(`Module${n}.hs`) });
    synced.set(id, newFileText(`Module${n}.hs`));
    activeId = id;
    scheduleCheck();
    return id;
  }

  // Closing a module moves it to the trash, the most recent first.
  function closeModule(id: number) {
    const index = modules.findIndex((m) => m.id === id);
    const [module] = modules.splice(index, 1);
    trash.unshift({ ...module, index });
    if (activeId === id) activeId = modules[Math.max(0, index - 1)].id;
    scheduleCheck();
  }

  // Always restores it, even if its path is taken (then it conflicts), so
  // returns null: no reason it can't be.
  function restoreModule(id: number): string | null {
    const trashed = trash.find((m) => m.id === id)!;
    trash.splice(trash.indexOf(trashed), 1);
    const { index, ...module } = trashed;
    modules.splice(Math.min(index, modules.length), 0, module);
    synced.set(id, module.source);
    activeId = id;
    scheduleCheck();
    return null;
  }

  function deleteModule(id: number) {
    trash.splice(trash.findIndex((m) => m.id === id), 1);
  }

  // Any name will do; it is made plain (normalizePath), and one that comes
  // to nothing leaves the name as it was.
  function renameModule(id: number, typed: string) {
    const name = normalizePath(typed);
    const module = modules.find((m) => m.id === id)!;
    if (name !== "" && module.name !== name) {
      const from = module.name;
      module.name = name;
      // A file as + made it is made anew: empty unless it is Haskell.
      if (!isHaskellFile(name) && module.source === newFileText(from)) module.source = "";
      if (isHaskellFile(name) && !isHaskellFile(from) && module.source === "") module.source = newFileText(name);
      synced.set(id, module.source);
      // The check, due now, waits for the header to take the name.
      if (isHaskellFile(name)) renameInHeader(module);
      scheduleCheck();
    }
  }
</script>

<div class="app">
  <header>
    <span class="title">
      <a class="home" href="/"><span class="full">The Glasgow Haskell Compiler</span><span class="short">GHC</span></a>
      <span class="subtitle">playground</span>
    </span>
    {#if shareNote}
      <span class="share-note" class:error={shareNoteError} role="status">{shareNote}</span>
    {/if}
    <LayoutSwitch bind:layout />
    <ProjectButtons ready={compiler.current !== null} {sizes} onlink={share} onsave={save} onload={load} />
    {#if compiler.current}
      <CompilerPicker
        compilers={compiler.compilers}
        current={compiler.current}
        downloaded={compiler.downloaded}
        onselect={selectCompiler}
        onclear={() => compiler.clearDownloads()}
      />
    {/if}
    <a class="source" href="https://github.com/serokell/ghc.dev" title="Source code, at {commit}">
      <code><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M10.226 17.284c-2.965-.36-5.054-2.493-5.054-5.256 0-1.123.404-2.336 1.078-3.144-.292-.741-.247-2.314.09-2.965.898-.112 2.111.36 2.83 1.01.853-.269 1.752-.404 2.853-.404 1.1 0 1.999.135 2.807.382.696-.629 1.932-1.1 2.83-.988.315.606.36 2.179.067 2.942.72.854 1.101 2 1.101 3.167 0 2.763-2.089 4.852-5.098 5.234.763.494 1.28 1.572 1.28 2.807v2.336c0 .674.561 1.056 1.235.786 4.066-1.55 7.255-5.615 7.255-10.646C23.5 6.188 18.334 1 11.978 1 5.62 1 .5 6.188.5 12.545c0 4.986 3.167 9.12 7.435 10.669.606.225 1.19-.18 1.19-.786V20.63a2.9 2.9 0 0 1-1.078.224c-1.483 0-2.359-.808-2.987-2.313-.247-.607-.517-.966-1.034-1.033-.27-.023-.359-.135-.359-.27 0-.27.45-.471.898-.471.652 0 1.213.404 1.797 1.235.45.651.921.943 1.483.943.561 0 .92-.202 1.437-.719.382-.381.674-.718.944-.943" /></svg><span class="hash">{commit}</span></code>
    </a>
  </header>

  {#if manualLink}
    <div class="notice">
      <span>Link:</span>
      <a href={manualLink} target="_blank" rel="noopener">{manualLink}</a>
      <button onclick={() => manualLink = ""}>Hide</button>
    </div>
  {/if}
  <main class="workspace" data-layout={layout}>
    <EditorPanel
      {modules}
      {trash}
      {activeId}
      status={checker.status}
      progress={compiler.progress}
      booting={compiler.booting}
      bootFraction={compiler.bootFraction}
      diagnostics={result?.diagnostics ?? []}
      idents={result?.idents ?? {}}
      checkedSources={checker.checkedSources}
      compiledIn={checker.result?.ms ?? null}
      {vimMode}
      compiler={compiler.current}
      {conflicts}
      inputs={inputsTab}
      highlight={(source) => compiler.highlight(source)}
      busy={compiler.busy === "load"}
      onstop={() => compiler.stop()}
      onselect={(id) => (activeId = id)}
      onadd={addModule}
      onclose={closeModule}
      onrestore={restoreModule}
      ondelete={deleteModule}
      onemptytrash={() => (trash = [])}
      onrename={renameModule}
      onchange={changeSource}
      ontogglevim={() => (vimMode = !vimMode)}
      bind:view={editorView}
    />
    <OutputPanel
      {result}
      runResult={runner.current}
      onshowmain={mainShown || main === undefined ? null : () => ((editorView = "editor"), (activeId = main.id), showEditor())}
      onshowinputs={editorView === "inputs" ? null : () => ((editorView = "inputs"), showEditor())}
      runOutput={runner.output}
      running={runner.running}
      waiting={runner.waiting}
      bind:picked={outputTab}
      flags={ghcFlags}
      bind:draftFlags
      onapply={applyFlags}
      flagStates={(selected) => compiler.flagStates([...offeredFlags], selected)}
      file={(modules.find((m) => m.id === activeId) ?? modules[0])?.name ?? null}
      {notebook}
      onrun={run}
      oninterrupt={() => runner.interrupt()}
    />
  </main>
</div>

{#snippet inputsTab()}
  <InputsPanel bind:stdin bind:argsText bind:envText {vimMode} />
{/snippet}

{#snippet notebook()}
  <Notebook
    paused={!result?.ok}
    active={outputTab === "notebook"}
    session={compiler.session}
    edits={checker.edits}
    initial={notebookCells}
    completions={result?.ok ? result.completions : null}
    {vimMode}
    ontogglevim={() => (vimMode = !vimMode)}
    onchange={(inputs) => (notebookCells = inputs)}
    onevaluate={(input, options) => compiler.ghci(input, inputs, options)}
    onreset={() => compiler.reset()}
  />
{/snippet}

<style>
  .app {
    height: 100vh;
    height: 100dvh;
    display: flex;
    flex-direction: column;
  }

  .notice {
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 6px 16px;
    background: var(--panel);
    color: var(--text-bright);
    font-size: 14px;
  }

  .notice a {
    flex: 1;
    min-width: 0;
    overflow: hidden;
    white-space: nowrap;
    text-overflow: ellipsis;
    color: var(--text);
  }

  .notice a:hover,
  .notice a:focus-visible {
    color: var(--text-bright);
  }

  .notice button {
    color: inherit;
    background: var(--tab-hover);
    border: 1px solid var(--border-strong);
    border-radius: 4px;
    padding: 4px 8px;
  }

  .notice button:hover {
    background: var(--border-strong);
    cursor: pointer;
  }

  header {
    min-height: 56px;
    padding: 10px 16px;
    box-sizing: border-box;
    /* One row, however narrow the window: what doesn't fit is cut off at
       the right, rather than the header growing. Cut, not scrolled, so that
       the compiler's menu can hang below it. */
    display: flex;
    align-items: center;
    gap: 20px;
    white-space: nowrap;
    overflow-x: clip;
    /* The same as the header of the main page. */
    background-color: #2b2155;
    background-image: radial-gradient(55% 140% at 12% 0%, #4b2f8f, transparent),
      radial-gradient(50% 130% at 90% 100%, #1d3f72, transparent);
  }
  /* The two parts of the title share a baseline, whatever their sizes.
     The title pushes the rest to the right. */
  .title {
    margin-right: auto;
    display: flex;
    align-items: baseline;
    column-gap: 14px;
  }
  .home {
    color: var(--text-bright);
    text-decoration: none;
    font-weight: 700;
    font-size: 16px;
  }
  .subtitle {
    font-size: 12px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--text-dim);
  }
  header > :global(*) {
    flex-shrink: 0;
  }
  .short {
    display: none;
  }
  /* The commit the page is built from, linking to the source; a button as
     the others are (ProjectButtons, CompilerPicker). */
  .source {
    height: 30px;
    padding: 0 12px;
    box-sizing: border-box;
    display: inline-flex;
    align-items: center;
    border: 1px solid rgba(255, 255, 255, 0.18);
    border-radius: 6px;
    background: rgba(255, 255, 255, 0.06);
    /* Dim, logo and all, as the compiler picker's "+ packages", until
       hovered. */
    color: var(--text-dim);
    font-size: 13px;
    text-decoration: none;
  }
  .source:hover {
    background: rgba(255, 255, 255, 0.12);
    color: var(--text-bright);
  }
  /* Its box trimmed to the digits (cap height to baseline), so that they
     are centred in the button. */
  .source code {
    font-size: inherit;
    text-box: trim-both cap alphabetic;
  }
  /* In the line of the hash, centred on its digits: the cap height. */
  .source svg {
    width: 14px;
    height: 14px;
    margin-right: 8px;
    vertical-align: calc((1cap - 14px) / 2);
    fill: currentColor;
  }
  /* Neutral, like the rest of the header: a colour would clash with its
     gradient. An error is set on a dark pill, where its red reads. The one
     part that gives way, its text wrapping, so that a long note doesn't
     push the buttons out. */
  .share-note {
    flex-shrink: 1;
    min-width: 0;
    white-space: normal;
    font-size: 13px;
    color: var(--text-bright);
  }
  .share-note.error {
    padding: 4px 10px;
    border-radius: 6px;
    background: rgba(0, 0, 0, 0.35);
    color: var(--error);
  }
  /* The panels side by side, whatever the width, or one of them on its
     own. The other stays, hidden, so that it keeps its state (the editor's
     undo, the notebook). */
  .workspace {
    flex: 1;
    min-height: 0;
    padding: 12px;
    display: grid;
    grid-template-columns: minmax(0, 11fr) minmax(0, 9fr);
    grid-template-rows: minmax(0, 1fr);
    gap: 12px;
  }
  .workspace[data-layout="editor"],
  .workspace[data-layout="output"] {
    grid-template-columns: minmax(0, 1fr);
  }
  .workspace[data-layout="editor"] > :global(.output-panel),
  .workspace[data-layout="output"] > :global(.editor-panel) {
    display: none;
  }

  /* Where the full header would be cut off (with the widest compiler's
     label, "GHC 10.0.1-alpha2+p"), the project's buttons (ProjectButtons)
     and the source link are only icons; where it would be even so, the
     title is "GHC". */
  @media (max-width: 1050px) {
    .hash {
      display: none;
    }
    .source {
      padding: 0 10px;
    }
    .source svg {
      margin-right: 0;
    }
  }
  @media (max-width: 830px) {
    .full,
    .subtitle {
      display: none;
    }
    .short {
      display: inline;
    }
  }
</style>
