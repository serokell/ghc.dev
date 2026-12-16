// Messages between the page (worker-client.svelte.ts) and the worker.

import type { Completions } from "../lib/completion";
import type { FlagStates, GhciOutput, Highlights, Inputs, LoadOutput, Module, ModuleHeader, RunResult } from "../lib/compiler";

// The Cache API cache that keeps the downloaded rootfs layers, by URL.
export const rootfsCache = "ghc-rootfs";

// Every request: what it takes, and what GHC answers.
export interface Calls {
  // rootfsUrls: the compiler's rootfs layers, in order. keep: the layers of
  // every compiler on offer, which stay cached; others (from earlier
  // deploys) are deleted. The answer has GHC's flags, which the client
  // adds to each load's completions.
  boot: { args: { rootfsUrls: string[]; runtimeUrl: string; keep: string[] }; result: { flags: string[] } };
  load: {
    args: { modules: Module[]; flags: string[] };
    result: Omit<LoadOutput, "completions"> & { completions: Omit<Completions, "flags"> | null };
  };
  run: { args: { inputs: Inputs }; result: Omit<RunResult, "ms"> };
  // names: as in GhciResult.
  ghci: { args: { input: string; inputs: Inputs }; result: GhciOutput & { names: string[] | null } };
  reset: { args: Record<string, never>; result: void };
  header: { args: { source: string }; result: ModuleHeader };
  highlight: { args: { source: string }; result: Highlights };
  flagStates: { args: { offered: string[]; selected: string[] }; result: FlagStates };
}

export type Call = keyof Calls;

export type Request = { [T in Call]: { id: number; type: T } & Calls[T]["args"] }[Call];

// Not a request: it doesn't wait its turn, and has no response. It
// interrupts the run or GHCi line that is request `target`, if GHC is
// evaluating it.
export type Interrupt = { type: "interrupt"; target: number };

export type ToWorker = Request | Interrupt;

// interrupted: whether an interrupt reached the run or GHCi line.
export type Response =
  | { type: "response"; id: number; ok: true; result: unknown; ms: number; interrupted: boolean }
  | { type: "response"; id: number; ok: false; error: string; ms: number; interrupted: boolean };

// How far booting has got.
export type Progress =
  | { phase: "download"; loaded: number; total: number }
  | { phase: "cache" }
  | { phase: "link" };

// What a run or a GHCi line printed since the last of these, in the order it
// was written: [stream, text] pairs. omitted: the characters beyond the
// limit (boot-core.mjs) so far.
export type Output = { type: "output"; writes: ["stdout" | "stderr", string][]; omitted: number };

// "cached": a layer is in the cache, once all of it has arrived.
export type ToClient = Response | ({ type: "progress" } & Progress) | { type: "cached" } | Output;
