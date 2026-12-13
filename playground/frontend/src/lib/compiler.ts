import type { Completions } from "./completion";
import type { Call } from "../wasm/protocol";

// The interface between the page and GHC, which runs compiled to WebAssembly
// in a Web Worker (worker-client.svelte.ts is its client).

export interface Module {
  // The file name, e.g. "Main.hs", "Data/Shape.hs" or "input.txt".
  name: string;
  source: string;
}

// A file name's extension: what follows the last `.` of its last path
// component ("Data/Shape.hs-boot" -> "hs-boot"); null if there is no `.`.
export function extension(name: string): string | null {
  const base = name.slice(name.lastIndexOf("/") + 1);
  const dot = base.lastIndexOf(".");
  return dot < 0 ? null : base.slice(dot + 1);
}

// The file name without its extension ("Data/Shape.hs" -> "Data/Shape").
export function stem(name: string): string {
  const ext = extension(name);
  return ext === null ? name : name.slice(0, -ext.length - 1);
}

// Whether a file is a Haskell module, for GHC; other files are only there
// for the program to read. boot-core.mjs and the driver tell them apart
// the same way.
const haskellExtensions = ["hs", "hs-boot"];
export function isHaskellFile(name: string): boolean {
  return haskellExtensions.includes(extension(name) ?? "");
}

// A path as a visitor types it, made plain: no empty or `.` components,
// and `..` takes the one before it away. Any name is allowed; "" if
// nothing is left of it.
export function normalizePath(name: string): string {
  const parts: string[] = [];
  for (const part of name.trim().split("/")) {
    if (part === "..") parts.pop();
    else if (part !== "" && part !== ".") parts.push(part);
  }
  return parts.join("/");
}

// The module a Haskell file holds, as its path says ("Data/Shape.hs" ->
// "Data.Shape"); null for another file, or one whose path doesn't spell a
// module's name ("data/shape.hs"). The driver (pathModule) has it the same
// way: a file whose path spells its module's name is loaded by that name, so
// GHC checks that it holds that module, as in a Cabal package; another file
// is loaded by its path, and may hold any module.
export function moduleName(name: string): string | null {
  if (!isHaskellFile(name)) return null;
  const parts = stem(name).split("/");
  return parts.every((part) => /^[\p{Lu}\p{Lt}][\p{L}\p{N}_']*$/u.test(part)) ? parts.join(".") : null;
}

// The path of a module's file, with the extension that `like` has (.hs or
// .hs-boot).
export function modulePath(module: string, like: string): string {
  return `${module.replaceAll(".", "/")}.${extension(like)}`;
}

// What a new file starts with: a module header if it is Haskell, else
// nothing.
export function newFileText(name: string): string {
  const module = moduleName(name);
  return module === null ? "" : `module ${module} where\n\n`;
}

// Where in a module's text its header names it, as GHC's parser found;
// lines and columns from 1, as GHC counts them.
export interface Position {
  line: number;
  column: number;
}
export type ModuleHeader =
  | { ok: false }
  | { ok: true; module: { name: string; start: Position; end: Position } | null };

// A module's spans for highlighting, as GHC's parser finds them (ghcHighlight
// in driver/Playground.hs): [kind, start line, start column, end line, end
// column], and for a qualified name the length of its qualifier.
export type HighlightKind = "var" | "varsym" | "con" | "consym" | "type" | "typesym" | "lit" | "comment" | "token";
export type HighlightSpan = [HighlightKind, number, number, number, number, number?];
export type Highlights = { ok: false } | { ok: true; spans: HighlightSpan[] };

// The offset in `text` of a position as GHC counts it: columns in code
// points, with a tab moving to the next multiple of 8.
export function offsetOf(text: string, { line, column }: Position): number {
  let offset = 0;
  for (let l = 1; l < line; l++) {
    const next = text.indexOf("\n", offset);
    if (next < 0) return text.length;
    offset = next + 1;
  }
  let col = 1;
  while (col < column && offset < text.length && text[offset] !== "\n") {
    col = text[offset] === "\t" ? (Math.floor((col - 1) / 8) + 1) * 8 + 1 : col + 1;
    offset += text.codePointAt(offset)! > 0xffff ? 2 : 1;
  }
  return offset;
}

// Files whose paths conflict with an earlier file's, by index, and why:
// the same path, or one that would make a file a folder too (`a` and
// `a/input.txt`), without a period (sentences, lib/text.ts). The earlier
// file is the one compiled and run; the later ones are left out, so they
// don't conflict with any others.
export function pathConflicts(names: string[]): Map<number, string> {
  const conflicts = new Map<number, string>();
  names.forEach((name, i) => {
    for (let j = 0; j < i; j++) {
      if (conflicts.has(j)) continue;
      const other = names[j];
      const why =
        other === name ? `An earlier tab is also ${name}`
        : other.startsWith(`${name}/`) ? `An earlier tab, ${other}, makes ${name} a folder`
        : name.startsWith(`${other}/`) ? `An earlier tab, ${other}, is a file, so it can't be a folder`
        : null;
      if (why) {
        conflicts.set(i, why);
        break;
      }
    }
  });
  return conflicts;
}

// An error or warning, as GHC reports it: the driver takes these from the
// GHC API as data, so nothing parses GHC's printed output.
export interface Diagnostic {
  // The module's file name, as in `Module.name`.
  file: string;
  // Lines and columns count from 1, and the end column is exclusive. As in
  // GHC, a tab moves the column to the next multiple of 8.
  start: { line: number; column: number };
  end: { line: number; column: number };
  severity: "error" | "warning";
  // The number in GHC-83865, for messages that have one.
  code: number | null;
  // The message without its location, as GHC prints it.
  message: string;
}

// For each flag that another turns on, that flag; for each selected flag
// that another turns off, that flag, if known. ok is false if GHC doesn't
// take the selected flags.
export type FlagStates =
  | { ok: false }
  | { ok: true; on: Record<string, string>; off: Record<string, string | null> };

// A load, as GHC reports it.
export interface LoadOutput {
  // Whether every module compiled.
  ok: boolean;
  // GHC's output, verbatim: progress, warnings and errors.
  messages: string;
  // The same warnings and errors, with their source spans.
  diagnostics: Diagnostic[];
  // The dumps that GHC produced. A module that fails to compile still has
  // the dumps of the stages that it got through.
  // By file, then by flag (-ddump-tc-ast): what each -ddump flag of the
  // load dumped of each module. A module's .hs-boot file's dumps are its.
  dumps: Record<string, Record<string, string>>;
  // Whether there is a `main` to run.
  hasMain: boolean;
  // The identifiers in each module that typechecked, by file.
  idents: Record<string, Ident[]>;
  // What the notebook completes: the names in scope after the load, and
  // the modules that can be imported; null if the load failed.
  completions: Completions | null;
}

// A load's outcome, as the page shows it.
export interface LoadResult extends LoadOutput {
  // The modules it is of: those loaded, or for a stopped load, those that
  // GHC has again.
  modules: Module[];
  // Whether the visitor stopped the load (Compiler.stop), and GHC was
  // restarted with the last successful load again, which this is.
  stopped: boolean;
  // How long GHC took over the load, in ms; null for a stopped one.
  ms: number | null;
}

// An identifier where it occurs, as the typechecker saw it: its span (lines
// and columns as a Diagnostic's), its name, its Unique (as GHC prints it,
// the renamer's), its type if it has one, and the module it is from if
// that is another.
export type Ident = [number, number, number, number, string, string, string | null, string | null];

export interface RunResult {
  stdout: string;
  stderr: string;
  // Characters printed beyond what is kept (a program that prints forever
  // mustn't use up the page's memory).
  omitted: number;
  exitCode: number;
  ms: number;
}

// A run's output so far, as it streams in.
export type RunOutput = Pick<RunResult, "stdout" | "stderr" | "omitted">;

export interface GhciResult {
  // GHC's reply (errors, :type), then what the line printed.
  output: string;
  // As in RunResult.
  omitted: number;
  // Whether it was interrupted.
  interrupted: boolean;
  // The names in scope after the line, if it changed them (an import, a
  // binding); else null. For completion.
  names: string[] | null;
}

// A package that a program can import.
export interface Package {
  name: string;
  version: string;
  // Whether it is from Hackage, rather than one that ships with GHC.
  hackage: boolean;
}

// A compiler that the playground offers: a GHC, with or without packages
// from Hackage. As in bundles.json (nix/pack-bundle.sh).
export interface CompilerInfo {
  // Stable across releases ("9.14+packages"), since links carry it.
  id: string;
  ghcVersion: string;
  // The release it is built on, as the page names it: "9.14.1",
  // "10.0.1-alpha2".
  release: string;
  // The rootfs, in layers that unpack in order; a compiler with packages
  // shares its first with the one without. The files are relative to the
  // list of bundles.
  rootfs: { file: string; size: number }[];
  // The download, in bytes: the layers' sizes added up.
  size: number;
  // The Hackage index state the packages are from; null without them.
  indexState: string | null;
  packages: Package[];
}

// "GHC 9.14.1 + packages", as the menu names a compiler.
export function compilerLabel(c: CompilerInfo): string {
  return `GHC ${c.release}${c.indexState !== null ? " + packages" : ""}`;
}

// What a run or a GHCi line is given. The program sees these arguments and
// this environment only, none of the page's or GHC's.
export interface Inputs {
  stdin: string;
  args: string[];
  // [name, value], in order: a later one of a name wins.
  env: [string, string][];
}

// A GHCi line's output so far, as it streams in.
export type GhciOutput = Pick<GhciResult, "output" | "omitted">;

// How a run or a GHCi line is asked for. onOutput gets the output so far as
// it streams in. Aborting the signal drops the request if it is still
// waiting its turn, and interrupts it if GHC is evaluating it, as Ctrl-C
// does in GHCi: the program sees UserInterrupt.
export interface Evaluation<T> {
  onOutput?: (output: T) => void;
  signal?: AbortSignal;
}

export interface Compiler {
  // The compilers on offer, in the menu's order; empty until known.
  readonly compilers: CompilerInfo[];
  // The one in use; null until known.
  readonly current: CompilerInfo | null;
  // The rootfs layers (their files, as in CompilerInfo) that the browser
  // has downloaded already.
  readonly downloaded: ReadonlySet<string>;
  // A compiler that was asked for (say, by a link) but isn't on offer, so
  // the default is used instead.
  readonly missing: string | null;
  // While GHC is starting, what it is doing ("Downloading GHC: 12 of 64 MB").
  readonly progress: string | null;
  // Whether GHC is starting, and how much of its download is done (0 to 1;
  // null when there's no measure, as while it links).
  readonly booting: boolean;
  readonly bootFraction: number | null;
  // GHC's session: it changes whenever modules are loaded into a fresh
  // GHCi, as after a successful load, or a restart that loads the last one
  // again. That loses GHCi's bindings.
  readonly session: number;
  // What GHC is working on, if anything.
  readonly busy: Exclude<Call, "boot"> | null;
  // Compile the modules, replacing any loaded before; with these flags too
  // (-ddump-*, -dsuppress-*), for this load only. A load that the visitor
  // stops gives the load GHC has again, if any; one that a switch of
  // compilers ends gives null.
  load(modules: Module[], flags?: string[]): Promise<LoadResult | null>;
  // Run `main` of the last successful load. null if it never ran: aborted
  // while it waited, or GHC was restarted.
  run(inputs: Inputs, options?: Evaluation<RunOutput>): Promise<RunResult | null>;
  // Evaluate a line in GHCi, in the context of the last successful load,
  // with the inputs that a run has. null if it never answered: aborted
  // while it waited, or GHC was restarted.
  ghci(input: string, inputs: Inputs, options?: Evaluation<GhciOutput>): Promise<GhciResult | null>;
  // Start a fresh GHCi session.
  reset(): Promise<void>;
  // A module's header, as GHC parses it.
  header(source: string): Promise<ModuleHeader>;
  // What a module is made of, for highlighting, as GHC parses it.
  highlight(source: string): Promise<Highlights>;
  // Which of the offered flags the selected ones turn on or off, by
  // implication, as GHC parses them (FlagStates).
  flagStates(offered: string[], selected: string[]): Promise<FlagStates>;
  // Stop GHC itself (a load that doesn't finish), which restarts it: GHC's
  // own work can't be interrupted. The last good load is repeated, before
  // the requests that wait.
  stop(): void;
  // Switch to another compiler. The request in progress and those waiting
  // end unanswered, and nothing is loaded in the new one until the next
  // load.
  select(id: string): void;
  // Forget every download. The compiler in use keeps running.
  clearDownloads(): Promise<void>;
}
