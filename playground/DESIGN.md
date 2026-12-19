# The GHC playground

The playground at ghc.dev/playground/ compiles and runs Haskell with GHC
itself, in the visitor's browser: GHC compiled to WebAssembly, in a Web
Worker. There is no compile server; the site is static files on S3 behind
CloudFront.

The first part describes what the visitor sees and what happens when. The
second describes how it is built, and why.

---

## Part 1: the product

### The page

A header, and two panels side by side: the editor on the left, the output
on the right. They stay side by side however narrow the window, and the
page doesn't scroll. Either can be shown on its own instead, to have the
width: see **Layout** below. A hidden panel keeps its state. The output's
links to the editor (`main`, "inputs") show it if it is hidden.

The header has:

- **Layout**, three buttons, one per layout: the editor only, both panels,
  the output only. Each icon is the page with the panels it shows filled.
- **The project's buttons**, each saying on hover what it does:
  - **Link** copies a link to the project: the files, the Inputs tab, the
    notebook's cells, the compiler and the dump flags. Where the clipboard
    isn't allowed, the link appears below the header for manual copying.
    Its hover says how long the link is.
  - **Save** downloads the same state as a JSON snapshot; its hover says
    the snapshot's size.
  - **Load** opens a snapshot as if it were a link.

  Opening a link or a snapshot replaces the files; the ones it replaces go
  to the trash, so that opening a link never loses work. A link that
  can't be read, or that asks for a compiler that isn't on offer, opens the
  page anyway and says so next to the buttons.
- **The compiler picker** ("GHC 9.14.1+p", "+p" for "+ packages", which
  the menu spells out): GHC 9.14, 9.12 and
  10.0 (an alpha, "GHC 10.0.1-alpha2"), each with or without a set of Hackage packages. Each entry shows its
  download size, and which are downloaded already. A compiler with
  packages shows what it adds to the one without ("+21 MB"), which it
  shares the rest with, so the sizes of the downloaded compilers add up
  to the storage they take, and don't change with what was picked.
  **Clear downloads**
  forgets them all. Picking another compiler downloads it if needed, and
  starts it with nothing loaded: a run or a notebook line in progress
  ends, and nothing is shown as compiled (so Run waits and the notebook is
  greyed out) until the new compiler has checked the modules. The notebook
  then runs its cells again.
- **The commit** the page was built from (`self.shortRev`, with `-dirty`
  for uncommitted changes), linking to the source on GitHub.

The page remembers the files, the trash, the inputs, the notebook, the
compiler, the flags and the layout between visits, in the browser's
storage. Without
storage (a private window), it works the same, and forgets.

### The editor

The editor shows one file at a time, in tabs.

- **Files.** `+` adds a file. Double-clicking a tab renames it, and `×`
  closes it, into the trash. Any name will do. A file is a Haskell module if
  its name ends in `.hs` or `.hs-boot`. Any other file (`input.txt`) is
  there for the program to read, at that path.
- **Module paths, as in a Cabal package.** A path that spells a module's
  name (`Data/Shape.hs` is `Data.Shape`) must hold that module: GHC finds
  it by that name and reports a header that names another
  (GHC-28623). A path that doesn't (`main.hs`, `lib/shape.hs`) may hold any
  module, as with `ghc main.hs lib/shape.hs`.
- **The file's name and the module's name stay in step**, both ways, when
  the path spells a module's name: renaming `Shapes.hs` to `Geometry.hs`
  renames the module in its header, and renaming the module in the header
  renames the file. A path that doesn't, and a header that doesn't parse,
  are left as they are.
- **Conflicts.** Two files with the same path, or paths that conflict, are
  allowed: the first is compiled, the others are shown as conflicting and
  left out until renamed.
- **Highlighting** is GHC's own reading of the module, from its parser:
  names, operators, constructors, types, literals, comments and keywords.
  A module that doesn't parse keeps its last highlighting, moved along
  with the edits.
- **Errors and warnings** are underlined at the spans GHC gives, and a dot
  on the module's tab shows the worst. Hovering shows the message under a
  bar with its kind and error code, linked to its page on
  errors.haskell.org.
- **Hovering an identifier** shows its type, its Unique and the module it
  is from, as the typechecker saw them at the last successful check of
  that module.
- **Vim mode**, toggled in the status bar, applies to every editor on the
  page. `gt` and `gT` move between the modules' tabs.

On the right of the tab row:

- **Trash** (only when it has files, with their count): each closed file,
  with Restore and Delete, and a way to empty it.
- **Inputs**: what a run and every notebook line are given. **stdin** as
  text; the **arguments**, one per line; and the **environment**, one
  `NAME=value` per line, where a line that isn't one is tinted red and left
  out. The program sees these arguments and this environment only, none of
  the page's or GHC's. A run reads stdin from the start; the notebook's
  lines share one stdin, as in GHCi, so each `getLine` gets the next line.
  It starts over when its text changes, on reset and on load.
- **Info** shows the compiler version, its build date, the
  packages a program can import (boot packages and Hackage packages apart),
  and a button that copies the versions for a bug report.

### Compiling

The modules are compiled 300 ms after typing stops, every module, every
time. An edit made while a check runs starts another when it finishes;
the status bar says "Checking…" until then, while the editor and the
output show the finished check's result, which is what GHC has.

The status bar says what is happening: the download and the link while GHC
starts, with a progress bar; then "Checking…", "Compiled" or "Failed to
compile", the count of errors and warnings, and how long after the last
edit the check finished. GHC's own work (a type family that doesn't
terminate, say) can't be interrupted, so while a check runs, **Stop GHC**
restarts GHC, which then loads the last good modules again. The status bar
then says "Stopped", and Run and the notebook carry on with those modules
until the next edit.

### The output panel

Run, Notebook, Messages and Dumps can all be selected from startup.
Compiler loading, errors and page reloads leave the selected tab in place.

**Run** runs `main` of module `Main`, when the visitor asks:

- Until then, it shows the **Run** button, under it "Run `main` with the
  supplied inputs". `main` links to the `Main` module's tab, and "inputs"
  to the Inputs tab, unless that tab is open.
- A run shows stdout, and stderr under it if there is any, as they are
  written: stdout line buffered, stderr unbuffered, as on a terminal.
  While it runs, the footer has **Interrupt**, which throws
  `UserInterrupt` to the program as Ctrl-C does. Afterwards, it says the
  exit code and how long the run took, and has **Run again**.
- The result stays as long as the files, the compiler and the inputs are
  what they were for it. Any change shows the Run button again; undoing the
  change brings the result back.
- Output is kept up to 4 million characters per stream; the rest is
  counted as discarded. Only the rows in view are drawn, so a program that
  prints a lot doesn't slow the page.
- The Run tab shows compilation progress or a link to error messages.
  Running the program requires a successful load and a `main`.
- Run during a check waits for it, and then runs the modules as they are,
  if they compile. While it waits, the footer has **Cancel**.

**Notebook** is GHCi, in the context of the last good load: module `Main`
if there is one, else every module, plus the Prelude.

- Each cell is a line (Shift+Enter for more), and Enter evaluates it. A
  statement's value is printed, declarations and `let` bind names, and
  `import` adds modules. `:type`, `:kind`, `:info` and `:browse` work, with
  GHCi's abbreviations (`:t`, `:i`, `:bro`). `:reload` (`:r`), or the
  button left of Reset, runs the cells again from fresh bindings, as for
  IO actions; it isn't kept as a cell.
- **`:set` and `:unset`** (`:se`, `:uns`) set GHC's flags for the
  notebook's lines (`:set -XMagicHash`, `:unset -fprint-explicit-foralls`,
  `:set -ddump-ds`, whose dumps show in the cell), and GHCi's `+t` and
  `+s`. `:set args` and `:set prog` take the place of the Inputs tab's
  arguments and of the program's name, for the lines after. `:set` alone
  shows what is set. The flags are the notebook's only, as with GHCi's
  `:seti`: the modules compile with their own. What `:set` sets lasts as
  the bindings do, so a cell that sets it sets it again when the cells
  run again.
- **Completion**, as GHCi's Tab: commands after `:`, modules after `import`
  and `:browse`, GHC's flags and GHCi's options after `:set` and `:unset`
  (only the flags it can undo), and otherwise the names in scope, qualified
  ones too.
  The rest of the shortest match shows shaded after the caret, and Tab
  takes it. Nothing is completed in strings or comments.
- The arrows on the first or last line browse the history. An earlier
  cell can be edited in place: Enter runs the notebook again with the
  change, Escape (or leaving the cell) undoes it, and a cell emptied and
  run is removed.
- The pencil right of Reset, or `:edit` (`:e`), shows the cells as one
  text, to edit at once, as a module is: the lines' numbers, and left of
  them each cell's number (`[2]`) on the line it starts on, and under it a
  status bar as the editor's, with the caret's line and column and the Vim
  toggle, and on its left **Run** (a triangle), which takes the text
  back to the cells, and **Discard**, which goes back to the
  cells as they were. **Discard** appears only when applying the text
  would change the cells. In Vim mode, `:x` appears beside **Run**
  and `:q!` beside **Discard**. `:q`, `:wq` and `ZZ` also apply the text,
  and `ZQ` discards.
  Each unindented line starts a cell, and the indented or blank lines
  after it are part of it. A cell that can't be written so (one with
  unindented lines after its first, or one that starts indented, ends with
  a blank line, or is a lone `:{`) goes between lines `:{` and `:}`, as in
  GHCi; a line `:}` is not valid in a cell. A command the notebook doesn't
  know (one that starts with `:`, as `:q`, or `:reload` and `:edit`, which
  only work as they are typed) is tinted red. The text is the cells
  exactly, and back: text → cells → text gives the same text, for any text
  that the cells give; text typed otherwise is read as closely as it can
  be (blank lines that end a cell are dropped, and so are `:{` and `:}` a
  cell doesn't need). A link made while the text is shown has its cells.
- A non-empty notebook from a link, a snapshot or browser storage opens
  in text mode. No cells run until **Run** runs the text as edited or
  **Discard** runs the original cells. An empty notebook opens in cell mode.
- Entering text mode interrupts any cell in progress. Replay waits until
  **Run** or **Discard**, then runs once from fresh bindings if entering
  text mode interrupted a cell, a new session started, or Run changed
  the cells. An unchanged cell keeps its output, dimmed, until replaced.
- A cell that takes a while offers **Interrupt**. Its output streams in,
  limited as a run's is. An interrupt stops only the run or the cell it
  belongs to, even if that is still waiting for another to finish.
- **Every successful load starts GHCi afresh**, so the cells run again,
  in order, and their old output stays dimmed until replaced. A cell that
  the visitor interrupted is skipped. An edit to the modules while a cell runs
  interrupts it: it runs again with the others after the edit's load.
- **Reset** (an eraser) starts GHCi afresh, and clears the cells and the
  history.
- Before the first successful load or while a module fails to compile,
  evaluation is paused. The notebook keeps its cells, and Edit as text
  remains available.

**Messages** is GHC's output exactly as `ghc` prints it: the
`[1 of 2] Compiling …` lines and the diagnostics with their source
excerpts. A red dot on the tab means the last check failed.

**Dumps** shows GHC's intermediate representations, one tab per module and
flag, named as `-ddump-to-file` would name the file
(`Main.dump-simpl`). It shows the dumps of the module in the editor.

- The **Flags** page selects the flags for every load. None are selected
  by default. It offers `-ddump-*`, `-dsuppress-*` and `-dno-typeable-binds`.
  The last flag prevents GHC from generating Typeable bindings,
  so a program that uses Typeable doesn't run (a flag that only hides them is proposed in
  [#23403](https://gitlab.haskell.org/ghc/ghc/-/issues/23403)). Only the dumps of stages the playground's GHC goes
  through are offered: it compiles to bytecode without `-O`, so there's no
  Cmm or assembly. A flag that turns others on or off (`-dsuppress-all`)
  shows them locked, as GHC parses them. **Generate** applies the flags.
- A module that fails still has the dumps of the stages it got through.
  Each configured dump tab stays selectable. It shows a notice when
  GHC has not produced that dump for the current file.

---

## Part 2: the implementation

### Where things are

| Path | What |
|---|---|
| `playground/frontend/` | The page: a Svelte app, built with Vite. |
| `playground/frontend/src/lib/compiler.ts` | The interface between the page and GHC. |
| `playground/frontend/src/lib/worker-client.svelte.ts` | Its implementation: the client of the worker. |
| `playground/frontend/src/wasm/` | The worker, and the boot code it shares with the smoke test. |
| `playground/driver/Playground.hs` | The driver: the GHC API, compiled to WebAssembly, behind JSFFI exports. |
| `nix/` | The build scripts that `flake.nix` calls, one per derivation. |
| `tests/smoke.mjs` | Boots each bundle in Node and checks loading, running and GHCi. |
| `playground/spec/` | The TLA+ model of the playground's concurrency. |
| `playground/WONTFIX.md` | Browser and upstream problems that the playground doesn't fix. |

### GHC in the browser

GHC 9.12, 9.14 and 10.0 for `wasm32-wasi` come from `ghc-wasm-meta`, and ship
the `ghc` library as shared libraries. The driver links against it, so
there's no fork, no Hadrian build and no `ghc-lib`.

The worker unpacks the compiler's rootfs (its libdir, pruned to what the
interpreter needs; the C libraries; the driver) into an in-memory file
system (`browser_wasi_shim`). Then `dyld.mjs`, GHC's JavaScript dynamic
linker, links the driver with the libraries it needs. The same dyld is
the RTS linker for GHC's interpreter, so GHC loads the packages' `.so`
files and runs bytecode in the same process. There's no `wasm-ld` and no
external interpreter, and no `SharedArrayBuffer`, so no special headers.

Older Safari can't run 9.14, and iOS can't run 9.12 or 9.14 (10.0 is
untested on either): see
`WONTFIX.md`.

Programs are compiled to bytecode and interpreted, as in GHCi. Native
WebAssembly code would need the assembler and the linker, which are
separate programs, so it can't be made in the browser.

### The driver

One module, `playground/driver/Playground.hs`, with CPP where 9.12, 9.14
and 10.0 differ. It keeps one GHC session alive across calls, behind an
`MVar`: GHC's session is single-threaded, so commands take turns.
Arguments and results are JSON strings, in the shapes of `compiler.ts`.

| Export | What it does |
|---|---|
| `ghcInit` | Starts the session: interpreter backend, in-memory linking, `-fforce-recomp`, `-v1`. |
| `ghcLoad` | Compiles the modules that the worker wrote to `/tmp/work`. Returns the messages, the diagnostics, the dumps, the identifiers' types, and the completions. Sets GHCi's context. |
| `ghcRun` | Runs `main`, with the inputs in `/tmp/run`. |
| `ghcGhci` | Evaluates one notebook line, or one of its commands. |
| `ghcReset` | Drops GHCi's bindings. |
| `ghcInterrupt` | Throws `UserInterrupt` to the running statement. |
| `ghcHeader`, `ghcHighlight` | Parse a module, for its name and for highlighting. |
| `ghcFlagStates` | Which offered flags the chosen ones turn on or off. |
| `ghcFlags` | GHC's flags, for completion after `:set`. |

Decisions in it:

- **The diagnostics and the Messages text come from the same data.** A log
  hook sees every diagnostic as GHC makes it. It renders it as GHC prints
  it, for Messages, and keeps its span, severity, code and message, for
  the editor. Nothing parses GHC's printed output.
- **Dumps through a dump hook**, kept by module and by flag. A failing
  module's earlier stages are already dumped, so they're kept. A notebook
  line's dumps (`:set -ddump-ds`) go on to GHC's own dump action instead,
  which prints them through the log hook, among the messages, where GHC
  makes them, as GHCi does.
- **Identifiers through a plugin.** A typechecker plugin builds the HIE AST
  of each module that typechecks and keeps each identifier's span, type,
  Unique and module, for the editor's hover.
- **Highlighting from GHC's parser**, on request, rather than a separate
  grammar: whatever GHC's syntax is, the highlighting agrees with it.
- **The program's stdio.** WASI has no `dup2`, so the driver points the
  program's `stdin`, `stdout` and `stderr` at `/tmp/run` by swapping the
  contents of the `Handle`s in place. The interpreted program shares the
  driver's `base`, so it sees the swap. Its arguments and environment are
  replaced the same way, so that it sees only the Inputs tab's. The worker
  makes `/tmp/run/stdout` and `/tmp/run/stderr` devices that pass each
  write on as it happens, which is how output streams.
- **Interrupts.** The statement being evaluated runs in a thread the
  driver knows. `ghcInterrupt` throws to it without taking the session,
  and GHC's interpreter passes the interrupt on, as for Ctrl-C in GHCi.
  GHC hands control back to JavaScript while it computes, which is how the
  interrupt gets through. GHC's own work (a load) can't be interrupted.
- **GHCi's commands are reimplemented** for the few the notebook offers
  (`:type`, `:kind`, `:info`, `:browse`, `:set`, `:unset`), following GHCi's
  code, since GHCi's UI isn't part of the `ghc` library.
- **`:set` sets the interactive context's flags**, not the session's, so
  that the notebook doesn't change how the modules compile, and every load
  and reset forgets them with the bindings. Package flags are refused:
  every package is exposed already, and a new package would need the
  session's flags. GHCi's other options (`+t`, `+s`) and `:set args` are
  the driver's, and are forgotten at the same moments.

### The worker and the client

`playground/frontend/src/wasm/worker.ts` boots GHC and answers requests;
`boot-core.mjs` has the boot itself (unpacking, linking, the devices), so
that the Node smoke test runs the same code as the browser.

- **The rootfs comes in layers**, unpacked in order, a later one's files
  replacing an earlier one's. A compiler has two: the compiler, and the
  driver (`libplayground.so`), so that a new driver costs a returning
  visitor its own 0.1 MB rather than the whole compiler again. A compiler
  with packages has the same two files and a third, the packages
  (`ghc/lib/hackage/`, their `.so` files and package DB entries, and the
  DB's cache, the one file it replaces). Switching between the two
  downloads only the packages, or nothing.
- **The layers are cached with the Cache API**, by URL. A layer's name is
  its hash, so a cached copy is always current. Layers of compilers no
  longer on offer are deleted at boot. The layers download at once, and
  each is unpacked as it streams in, from a queue of chunks rather than
  one growing buffer, which would make the big `.so` files quadratic.
- **Requests are queued** in the page, and sent one at a time, as the
  session takes them. The page checks at most one load at a time: edits
  made meanwhile start one more when it finishes.
- **Interrupts name their request.** A run or a notebook line is
  interrupted by aborting its request: one still queued is dropped, and
  for the one in progress the worker is sent an interrupt with its id,
  which it passes to GHC only if that request is the one evaluating. The
  answer says whether the interrupt reached it.
- **Stopping GHC** terminates the worker, since GHC's own work can't be
  interrupted. A new worker boots from the cached bundle, and the last
  good load is repeated, before the queued requests, so that the page
  carries on. The client keeps that load; the stopped load's result is
  it. Switching compilers ends the queued requests as well.
- **One worker at a time.** A session takes hundreds of MB, and wasm32
  memory is capped at 4 GB.
- **Visitor code can't call JavaScript**, only because GHC can't compile
  `foreign import javascript` in the browser: 9.14 tries to start a
  process (`createPipe`), and 9.12 looks for a C header that the rootfs
  doesn't have. Code from a link runs without a click (the notebook
  replays its cells), so a GHC that could compile it would let a link run
  JavaScript in the worker, on the site's origin. Check this whenever GHC
  is upgraded.

### The page

- **Runs are explicit.** An edit doesn't run the program. A run's result
  is kept with a key (the compiler, the files as loaded, the inputs) and
  shown whenever the current key matches. A run can't be restarted by an
  edit in any case: the edit's load waits for the run, which holds the
  session. A run asked for during a check waits for it, and takes its key
  as it is sent, so that no other load comes between.
- **The notebook replays.** A load starts GHCi afresh, so the notebook
  runs its cells again: it follows the compiler's session, which changes
  with every successful load, and with a restart that loads the last good
  load again. An edit interrupts the cell in progress: its result would be
  of the old code, and the load can't happen until it stops. A new replay
  aborts the previous one's cell and ignores its answer.
- **The concurrency is model checked.** `playground/spec/Playground.tla`
  is a TLA+ model of the check loop, Run, the notebook's replays, the
  client's queue and the worker, with the visitor editing, running,
  interrupting, stopping and switching at any moment. TLC checks that
  interrupts hit only their target, that the run and cell output shown is
  of the modules shown as compiled, that GHC has those modules, that only
  the visitor stops a cell, and that checks, runs and replays end. The
  code's names follow the spec's actions.
  `nix build .#playground-spec-pdf` typesets it with TLATeX.
- **Completion is matched in the page.** Each load sends the names in
  scope and the importable modules once; a notebook line that changes the
  names in scope sends them again. GHC's flags, which change only with
  the compiler, come once with its boot, and the client adds them to each
  load's. The page matches the word at the caret
  against them, so typing never waits on GHC.
- **Links** put the whole project in the URL's fragment, as JSON,
  compressed with raw deflate and written in base64url, after a version
  (`#v1.…`). The fragment never reaches the server, so nothing about a
  project does. A version's format never changes once published: a new
  format gets a new version, and the old ones are still read. A snapshot
  is the same JSON in a file.
- **Text is centred by its capitals and baseline** (`text-box: trim-both
  cap alphabetic`), where the browser supports it, rather than by
  font-specific offsets. Safari doesn't trim a notebook cell's editor,
  which makes the cell taller (`WONTFIX.md`).

### The build

Everything deployed is the output of a Nix derivation, with every input
pinned by `flake.lock` or a hash; the only impure step is the upload.

- **Derivations:** the JS runtime (dyld and its companions from the
  compiler's libdir, with `browser_wasi_shim` bundled in, rather than
  imported from esm.sh at run time), the driver, the Hackage packages,
  the rootfs, each compiler's bundle, and all bundles combined. Each is a
  script under `nix/`, which takes its inputs as arguments, so it can be
  run by hand too.
- **Everything ABI-coupled comes from one compiler:** the JS runtime, the
  RTS, the libraries and the driver.
- **Hackage packages** (`hackagePackages` in `flake.nix`, as of
  `hackageIndexState`) are built for each GHC from tarballs that Nix
  fetches by the hashes in `nix/hackage-<ver>.json`, with boot packages
  held at GHC's versions. `nix run .#lockHackage-<ver>` regenerates the
  lock.
- **Content-addressed files.** Every file the playground downloads, other
  than its `index.html`, is named by its hash: the scripts, each rootfs layer,
  each JS runtime's directory, and the list of compilers
  (`bundles-<hash>.json`, which `index.html` names). Browsers and
  CloudFront can then keep them forever, and a deploy never breaks a page
  that's already open. The deploy uploads them with `Cache-Control:
  immutable` and `index.html` with `no-cache`.
- **The page paints before its script arrives.** The styles are inlined,
  and `loadApp` in `index.html` downloads the scripts, showing progress,
  before running them.
- **Tests:** `nix flake check` runs the smoke test against each compiler's
  bundle in Node, and TLC on `playground/spec/Playground.tla`.
