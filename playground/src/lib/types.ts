// The page's own state, as opposed to the compiler's (see compiler.ts).

export interface EditorModule {
  id: number;
  name: string;
  source: string;
}

// A closed module, kept until it is restored or deleted for good.
export interface TrashedModule extends EditorModule {
  // Where it was among the modules, to put it back there.
  index: number;
}

// "stopped": the visitor stopped the check, and GHC has the last modules
// that compiled.
export type CompileStatus = "checking" | "ok" | "failed" | "stopped";

// A dump is shown by its flag (-ddump-tc-ast); "flags" is the Dumps tab's
// page for picking the flags.
export type OutputTab = "run" | "notebook" | "messages" | "flags" | `-ddump-${string}`;
