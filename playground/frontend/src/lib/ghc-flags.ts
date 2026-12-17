// The flags that the Dumps tab can turn on: each -ddump flag is a tab of
// its own. Only those of the stages that the playground's GHC goes
// through: it compiles to bytecode, without -O, so there is no Cmm or
// assembly, and the optimiser's passes other than the simplifier don't run.
// And only those whose output is a dump, as -ddump-to-file would write to
// a file: not -ddump-if-trace or -ddump-rn-stats, which GHC prints as
// messages, or -ddump-verbose-inlinings, which only changes what
// -ddump-inlinings prints. All of them are in GHC 9.12 and 9.14.

export interface FlagGroup {
  title: string;
  flags: readonly string[];
}

export const dumpFlagGroups: readonly FlagGroup[] = [
  { title: "Parser", flags: ["-ddump-parsed", "-ddump-parsed-ast"] },
  { title: "Renamer", flags: ["-ddump-rn", "-ddump-rn-ast", "-ddump-rn-trace"] },
  {
    title: "Typechecker",
    flags: ["-ddump-tc", "-ddump-tc-ast", "-ddump-tc-trace", "-ddump-cs-trace", "-ddump-ec-trace", "-ddump-types"],
  },
  // What GHC writes for the module: derived instances, and spliced code.
  { title: "Deriving", flags: ["-ddump-deriv"] },
  { title: "Splices", flags: ["-ddump-splices"] },
  { title: "Desugarer", flags: ["-ddump-ds-preopt", "-ddump-ds"] },
  {
    title: "Core",
    flags: [
      "-ddump-simpl",
      "-ddump-simpl-iterations",
      "-ddump-simpl-stats",
      "-ddump-simpl-trace",
      "-ddump-occur-anal",
      "-ddump-inlinings",
      "-ddump-rules",
      "-ddump-rule-firings",
      "-ddump-rule-rewrites",
      "-ddump-core-stats",
      "-ddump-prep",
    ],
  },
  // The interpreter has no -ddump-stg-final: that is dumped on the way to
  // native code. -ddump-stg-cg is the STG that the bytecode generator gets.
  { title: "STG", flags: ["-ddump-stg-from-core", "-ddump-stg-unarised", "-ddump-stg-cg"] },
  { title: "Bytecode", flags: ["-ddump-bcos"] },
];

export const suppressFlags: readonly string[] = [
  "-dsuppress-all",
  "-dsuppress-uniques",
  "-dsuppress-idinfo",
  "-dsuppress-unfoldings",
  "-dsuppress-module-prefixes",
  "-dsuppress-type-signatures",
  "-dsuppress-type-applications",
  "-dsuppress-coercions",
  "-dsuppress-coercion-types",
  "-dsuppress-var-kinds",
  "-dsuppress-ticks",
  "-dsuppress-core-sizes",
  "-dsuppress-timestamps",
  "-dsuppress-stg-exts",
  "-dsuppress-stg-reps",
];

export const otherFlags: readonly string[] = ["-dno-typeable-binds"];

// What every load has until the visitor picks otherwise: the Core, without
// what only makes it longer: the uniques, the module prefixes and the
// IdInfo. The type applications and the coercions stay, as they are what
// shows polymorphism, dictionaries and casts at work.
// The Typeable bindings that every type gets stay too: -dno-typeable-binds
// doesn't only hide them, it doesn't make them, and then a program that
// uses Typeable doesn't run. A flag that only hides them is proposed in
// https://gitlab.haskell.org/ghc/ghc/-/issues/23403.
export const defaultFlags: readonly string[] = [
  "-ddump-simpl",
  "-dsuppress-uniques",
  "-dsuppress-idinfo",
  "-dsuppress-module-prefixes",
];

const known = new Set([...dumpFlagGroups.flatMap((g) => g.flags), ...suppressFlags, ...otherFlags]);
const order = [...known];
// Every flag offered, in order.
export const offeredFlags: readonly string[] = order;

// Flags as the page keeps them: known ones only, each once, in the order
// above (the dumps' tabs follow it).
export function normalizeFlags(flags: readonly unknown[]): string[] {
  return order.filter((f) => flags.includes(f));
}

export const isDumpFlag = (flag: string) => flag.startsWith("-ddump-");
// Traces aren't opened unless picked: one is there even when its stage
// failed, and it is long.
export const isTrace = (flag: string) => /-(trace|stats)$/.test(flag);
