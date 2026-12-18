// The playground's GHC, booted from the bundle in Node, through the same
// code as the browser's worker (playground/frontend/src/wasm/boot-core.mjs).
//
// Usage: node tests/smoke.mjs <bundle dir>

import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import { Readable } from "node:stream";

import { bootGhc, extractTarGz, mergeLayers, outputLimit } from "../playground/frontend/src/wasm/boot-core.mjs";
import { suggest, unknownCommand } from "../playground/frontend/src/lib/completion.ts";
import { fromText, readText, toText } from "../playground/frontend/src/lib/notebook-text.ts";
import { defaultFlags, dumpFlagGroups, otherFlags, suppressFlags } from "../playground/frontend/src/lib/ghc-flags.ts";

const bundleDir = process.argv[2];
if (!bundleDir) {
  console.error("usage: node tests/smoke.mjs <bundle dir>");
  process.exit(2);
}

// Under Node, dyld.mjs uses Node's own WASI and the real file system. This
// makes it take the browser's path: browser_wasi_shim and an in-memory
// file system.
globalThis.Deno = {};
const wasm = path.resolve(bundleDir, "wasm");
const shim = await import(path.join(wasm, "browser_wasi_shim.mjs"));
const dyld = await import(path.join(wasm, "dyld.mjs"));

const bundle = JSON.parse(fs.readFileSync(path.join(bundleDir, "bundle.json"), "utf8"));
let started = performance.now();
const lap = (what) => {
  const now = performance.now();
  console.log(`${what}: ${Math.round(now - started)} ms`);
  started = now;
};

const layers = await Promise.all(
  bundle.rootfs.map((l) => extractTarGz(Readable.toWeb(fs.createReadStream(path.join(bundleDir, l.file))), shim)),
);
const { rootfs, hsLibDir } = mergeLayers(shim, layers);
lap("extract");
// What runs and GHCi lines print, as it streams in.
let streamed = [];
const ghc = await bootGhc({
  shim,
  dyld,
  rootfs,
  hsLibDir,
  onOutput: (s, l) => console.log(`[${s}] ${l}`),
  onProgramOutput: (stream, text, omitted) => streamed.push({ stream, text, omitted }),
});
const ghci = async (input) => (await ghc.ghci(input)).output;
lap("link and start GHC");

// Whether the bundle has the Hackage packages; the tests that use them
// are skipped for a compiler without them.
const hackage = bundle.packages.some((p) => p.hackage);
console.log(`GHC ${bundle.ghcVersion}, compiler ${bundle.id}`);

let failures = 0;
async function test(name, body) {
  const start = performance.now();
  try {
    await body();
    console.log(`ok    ${name} (${Math.round(performance.now() - start)} ms)`);
  } catch (e) {
    failures++;
    console.log(`FAIL  ${name}\n${e.stack ?? e}`);
  }
}

async function hackageTest(name, body) {
  if (hackage) await test(name, body);
  else console.log(`skip  ${name} (no Hackage packages)`);
}

// A dump of each stage.
const allStages = ["-ddump-parsed-ast", "-ddump-rn-ast", "-ddump-tc-ast", "-ddump-simpl", "-ddump-stg-cg"];
const main = (source) => [{ name: "Main.hs", source }];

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

await test("the example loads, with every dump", async () => {
  const r = await ghc.load(example, allStages);
  assert.equal(r.ok, true, r.messages);
  assert.equal(r.hasMain, true);
  assert.deepEqual(r.diagnostics, []);
  // Each module's own.
  assert.deepEqual(Object.keys(r.dumps).sort(), ["Main.hs", "Shapes.hs"]);
  for (const file of ["Main.hs", "Shapes.hs"]) {
    assert.deepEqual(Object.keys(r.dumps[file]).sort(), [...allStages].sort());
  }
  assert.match(r.dumps["Shapes.hs"]["-ddump-simpl"], /area/);
  assert.doesNotMatch(r.dumps["Main.hs"]["-ddump-simpl"], /^area\b/m);
  // A module in a directory, by its path.
  const nested = await ghc.load([
    { name: "Main.hs", source: "import A.B\nmain :: IO ()\nmain = print b\n" },
    { name: "A/B.hs", source: "module A.B where\nb :: Int\nb = 1\n" },
  ], ["-ddump-simpl"]);
  assert.equal(nested.ok, true, nested.messages);
  assert.deepEqual(Object.keys(nested.dumps).sort(), ["A/B.hs", "Main.hs"]);
  assert.match(nested.dumps["A/B.hs"]["-ddump-simpl"], /^b\b/m);
  // The tests that follow run the example.
  assert.equal((await ghc.load(example)).ok, true);
  // From 10.0, -v1 hides the source paths.
  assert.match(r.messages, /Compiling Shapes(?: +\( Shapes\.hs, interpreted \))?\n/);
  assert.match(r.messages, /Compiling Main(?: +\( Main\.hs, interpreted \))?\n/);
});

await test("the example runs, reading stdin", async () => {
  const r = await ghc.run("World\n");
  assert.equal(r.exitCode, 0, r.stderr);
  assert.equal(r.stdout, "Hello, World!\n[3.141592653589793,6.0]\n9.141592653589793\n");
  assert.equal(r.stderr, "");
});

await test("a GHCi line reads the stdin it is given", async () => {
  const r = await ghc.ghci("main", "Notebook\n");
  assert.equal(r.output, "Hello, Notebook!\n[3.141592653589793,6.0]\n9.141592653589793\n");
});

await test("a program reads stdin to the end", async () => {
  assert.equal((await ghc.load(main("main :: IO ()\nmain = getContents >>= putStr\n"))).ok, true);
  const r = await ghc.run("one\ntwo\n");
  assert.equal(r.exitCode, 0, r.stderr);
  assert.equal(r.stdout, "one\ntwo\n");
  assert.equal((await ghc.ghci("main", "three\n")).output, "three\n");
  assert.equal((await ghc.run("four")).stdout, "four");
  assert.equal((await ghc.load(example)).ok, true);
});

await test("the notebook's lines read one stdin, which starts over when it changes", async () => {
  const line = async (input, stdin) => (await ghc.ghci(input, stdin)).output;
  assert.equal(await line("getLine", "a\nb\nc\n"), '"a"\n');
  assert.equal(await line("getLine", "a\nb\nc\n"), '"b"\n');
  // A run reads it from the start, and the notebook carries on.
  assert.equal((await ghc.run("a\nb\nc\n")).stdout, "Hello, a!\n[3.141592653589793,6.0]\n9.141592653589793\n");
  assert.equal(await line("getLine", "a\nb\nc\n"), '"c"\n');
  assert.match(await line("getLine", "a\nb\nc\n"), /end of file/);
  assert.equal(await line("getLine", "d\ne\n"), '"d"\n');
  await ghc.reset();
  assert.equal(await line("getLine", "d\ne\n"), '"d"\n');
  assert.equal((await ghc.load(example)).ok, true);
  assert.equal(await line("getLine", "d\ne\n"), '"d"\n');
  assert.equal(await line("getContents", "d\ne\n"), '"e\\n"\n');
});

await test("a program has the arguments and environment it is given, and no others", async () => {
  const source = "import System.Environment\nimport qualified System.Environment.Blank as Blank\nmain :: IO ()\nmain = getArgs >>= print >> Blank.getEnvironment >>= print\n";
  assert.equal((await ghc.load(main(source))).ok, true);
  const r = await ghc.run("", ["one", "", "three four"], [["A", "1"], ["EMPTY", ""], ["EQ", "x=y"]]);
  assert.equal(r.stdout, '["one","","three four"]\n[("A","1"),("EMPTY",""),("EQ","x=y")]\n', r.stderr);
  assert.equal((await ghc.run("")).stdout, "[]\n[]\n");
  assert.equal(await ghci("getArgs"), "[]\n");
  assert.equal((await ghc.ghci("getArgs", "", ["x"], [])).output, '["x"]\n');
  assert.equal((await ghc.ghci('Blank.getEnv "A"', "", [], [["A", "1"]])).output, 'Just "1"\n');
});

await test("a file that isn't Haskell is there for the program to read", async () => {
  const r = await ghc.load([
    { name: "Main.hs", source: 'main :: IO ()\nmain = readFile "data/input.txt" >>= putStr\n' },
    { name: "data/input.txt", source: "hello\n" },
  ]);
  assert.equal(r.ok, true, r.messages);
  const run = await ghc.run("");
  assert.equal(run.stdout, "hello\n", run.stderr);
});

await test("GHC finds a module's name in its header, and where it is", async () => {
  const at = (line, column) => ({ line, column });
  assert.deepEqual(await ghc.header("module Hello where\n"), {
    ok: true, module: { name: "Hello", start: at(1, 8), end: at(1, 13) },
  });
  assert.deepEqual(await ghc.header("-- comment\n{- module Fake -}\nmodule Data.Shape\n  ( area ) where\n"), {
    ok: true, module: { name: "Data.Shape", start: at(3, 8), end: at(3, 18) },
  });
  // As GHC counts columns: a tab goes to the next multiple of 8.
  assert.deepEqual((await ghc.header("module\tTabbed where\n")).module.start, at(1, 9));
  // The body isn't parsed.
  assert.deepEqual((await ghc.header("module M where\nx = = =\n")).module.name, "M");
  assert.deepEqual(await ghc.header("main = print 1\n"), { ok: true, module: null });
  assert.deepEqual(await ghc.header("module where\n"), { ok: false });
});

await test("GHC's parser tells what a module is made of, for highlighting", async () => {
  const source = [
    "{-# LANGUAGE LambdaCase #-}",
    "module M (f) where",
    "import qualified Data.Map as Map",
    "-- a comment",
    "f :: Int -> Maybe Int",
    "f = \\case 0 -> Just 1; n -> Map.lookup n Map.empty",
    "g = \\case Just x -> x; Nothing -> 0",
    "",
  ].join("\n");
  const r = await ghc.highlight(source);
  assert.equal(r.ok, true);
  // The text of each span (no tabs or wide characters here), by kind.
  const lines = source.split("\n");
  const text = ([, sl, sc, el, ec]) => sl === el ? lines[sl - 1].slice(sc - 1, ec - 1) : "<multiline>";
  const of = (kind) => r.spans.filter((s) => s[0] === kind).map(text);
  for (const t of ["module", "where", "import", "qualified", "as", "\\", "case", "::", "->", "="]) {
    assert.ok(of("token").includes(t), `token ${t} in ${JSON.stringify(of("token"))}`);
  }
  // Nothing longer than a token: not the anchor of the alternatives' layout,
  // nor a match's patterns, "Just x".
  assert.ok(of("token").every((t) => t.length <= 9 && !t.includes(" ")), JSON.stringify(of("token")));
  assert.ok(of("comment").includes("-- a comment"), JSON.stringify(of("comment")));
  assert.deepEqual(of("lit").sort(), ["0", "0", "1"]);
  assert.deepEqual([...new Set(of("type"))].sort(), ["Int", "Maybe"]);
  assert.deepEqual(of("con"), ["Just", "Just", "Nothing"]);
  assert.ok(of("var").includes("f") && of("var").includes("Map.lookup"), JSON.stringify(of("var")));
  // Map.lookup's qualifier, Map., is 4 characters.
  assert.equal(r.spans.find((s) => text(s) === "Map.lookup")[5], 4);
  assert.deepEqual(await ghc.highlight("f = = =\n"), { ok: false });
});

await test("each identifier has its Unique and, from the typechecker, its type", async () => {
  const r = await ghc.load(main("main :: IO ()\nmain = print (area 2)\n\narea :: Double -> Double\narea r = pi * r * r\n"));
  assert.equal(r.ok, true);
  const idents = r.idents["Main.hs"];
  // [startLine, startColumn, endLine, endColumn, name, unique, type, module]
  const at = (line, column) => idents.filter(([sl, sc, el, ec]) => sl === line && sc === column);
  const [area] = at(5, 1);
  assert.equal(area[4], "area");
  assert.equal(area[6], "Double -> Double");
  assert.equal(area[7], null);
  // The binder of r and its uses are the same name: one Unique.
  const rs = idents.filter((i) => i[4] === "r");
  assert.equal(rs.length, 3);
  assert.equal(new Set(rs.map((i) => i[5])).size, 1);
  assert.equal(rs[0][6], "Double");
  // The use of area in main is the name that line 5 binds.
  assert.equal(at(2, 15)[0][5], area[5]);
  const [print] = at(2, 8);
  assert.equal(print[4], "print");
  assert.match(print[6], /^Show a => a -> IO \(\)$/);
  assert.ok(print[7], "print is from another module");
  // In a do block too, which GHC typechecks as the binds it stands for.
  const io = await ghc.load(main("main :: IO ()\nmain = do\n  name <- getLine\n  print name\n"));
  const typeOf = (line, column) => io.idents["Main.hs"].find(([sl, sc]) => sl === line && sc === column)?.[6];
  assert.equal(typeOf(3, 3), "String");
  assert.equal(typeOf(3, 11), "IO String");
  assert.match(typeOf(4, 3), /^Show a => a -> IO \(\)$/);
  assert.equal(typeOf(4, 9), "String");
  // Where the typechecker gives none: a name in a signature, an import list
  // or an instance has its thing's type; a constructor too, and a type or
  // a class its kind. A type variable has none.
  const more = await ghc.load(main([
    "import Data.List (sortOn)",
    "data P = P Int",
    "class C a where",
    "  c :: a -> Int",
    "instance C P where",
    "  c (P n) = n",
    "main :: IO ()",
    "main = print (c (P 1), sortOn negate [1 :: Int])",
    "",
  ].join("\n")));
  assert.equal(more.ok, true, more.messages);
  const moreType = (line, column) => more.idents["Main.hs"].find(([sl, sc]) => sl === line && sc === column)?.[6];
  assert.equal(moreType(1, 19), "Ord b => (a -> b) -> [a] -> [a]");
  assert.equal(moreType(2, 10), "Int -> P");
  assert.equal(moreType(3, 7), "Type -> Constraint");
  assert.equal(moreType(3, 9), null);
  assert.equal(moreType(4, 3), "C a => a -> Int");
  assert.equal(moreType(6, 3), "P -> Int");
  assert.equal(moreType(7, 1), "IO ()");
  // No dictionaries.
  assert.ok(idents.every((i) => !i[4].startsWith("$")), JSON.stringify(idents.map((i) => i[4])));
  // A module that doesn't typecheck has none.
  const bad = await ghc.load(main("main = putStrLn True\n"));
  assert.deepEqual(bad.idents, {});
});

await test("a load has the notebook's completions", async () => {
  const r = await ghc.load(example);
  assert.equal(r.ok, true, r.messages);
  // Main's, the module it imports, and the Prelude, qualified too.
  for (const name of ["main", "area", "Circle", "Shape", "map", "Prelude.map", ">>=", "Prelude..", "Functor"]) {
    assert.ok(r.completions.names.includes(name), name);
  }
  // The loaded modules first, then every package's.
  assert.deepEqual(r.completions.modules.slice(0, 2).sort(), ["Main", "Shapes"]);
  assert.ok(r.completions.modules.includes("Data.Map"));
  assert.ok(r.completions.modules.includes("Data.List"));
  assert.equal(new Set(r.completions.modules).size, r.completions.modules.length);
  // A notebook line that changes them sends them again: an import, a
  // binding. Reset brings back the load's.
  const imported = await ghc.ghci("import Data.Char");
  assert.ok(imported.names.includes("toUpper"));
  assert.ok(!r.completions.names.includes("toUpper"));
  assert.equal((await ghc.ghci(":type toUpper")).names, null);
  assert.ok((await ghc.ghci("let shout = map toUpper")).names.includes("shout"));
  await ghc.reset();
  assert.equal((await ghc.ghci(":type map")).names, null);
  assert.ok((await ghc.ghci("import Data.Char")).names.includes("toUpper"));
  await ghc.reset();
  // None for a load that fails.
  const bad = await ghc.load(main("main = putStrLn True\n"));
  assert.equal(bad.completions, null);
  assert.equal((await ghc.load(example)).ok, true);
});

await test("GHC gives the flags that :set completes", async () => {
  const flags = await ghc.flags();
  for (const flag of ["-XMagicHash", "-XNoMagicHash", "-fprint-explicit-foralls", "-Wall", "-ddump-ds"]) {
    assert.ok(flags.includes(flag), flag);
  }
});

await test("the notebook completes what GHC gives", async () => {
  const r = await ghc.load(example);
  assert.equal(r.ok, true, r.messages);
  // As the page has them: the load's, and the flags from GHC's boot.
  const completions = { ...r.completions, flags: await ghc.flags() };
  const cases = [
    ["are", "a"],
    ["Prelude.ma", "p"],
    ["import Data.Ma", "p"],
    [":browse Data.Ma", "p"],
    [":set -fprint-explicit-fora", "lls"],
    [":se -XMagicH", "ash"],
    [":set -Wall -ddump-d", "s"],
    [":set +", "s"],
    [":set ar", "gs"],
    // What follows :set args is the program's.
    [":set args -fprint-explicit-fora", null],
    // :unset only what it can undo.
    [":unset -XMagicH", "ash"],
    [":unset -XNoMagicH", null],
    [":unset -fno-print-explicit-fora", null],
    [":uns pr", "og"],
    // Not in a string.
    ['putStrLn "ma', null],
  ];
  for (const [before, rest] of cases) assert.equal(suggest(before, completions), rest, before);
  // A line's names, with the load's modules and flags.
  const line = await ghc.ghci("let shouting = 1");
  const after = { ...completions, names: line.names };
  assert.equal(suggest("shou", after), "ting");
  assert.equal(suggest(":set -XMagicH", after), "ash");
  await ghc.reset();
});

await test("the notebook's cells as text read back as they were", async () => {
  const cells = ["1 + 1", "let f 0 = 1\n    f n = n * f (n - 1)", "data R = R {\n  x :: Int\n}", ":{", "", " x", "y\n"];
  const text = toText(cells);
  assert.equal(text, [
    "1 + 1", "let f 0 = 1", "    f n = n * f (n - 1)", ":{", "data R = R {", "  x :: Int", "}", ":}",
    ":{", ":{", ":}", ":{", "", ":}", ":{", " x", ":}", ":{", "y", "", ":}",
  ].join("\n"));
  assert.deepEqual(fromText(text), cells);
  // Any cells (without a line :}), made of awkward lines.
  const lines = [":{", "{", "}", "", " ", "x", "  y", " :}"];
  let seed = 1;
  const pick = (n) => (seed = (seed * 48271) % 2147483647) % n;
  for (let k = 0; k < 20000; k++) {
    const some = Array.from({ length: pick(5) }, () => Array.from({ length: 1 + pick(3) }, () => lines[pick(lines.length)]).join("\n"));
    assert.deepEqual(fromText(toText(some)), some, JSON.stringify(some));
  }
  // Text as one might type it: blank lines at the ends of cells go, as do
  // :{ and :} that aren't needed, and a :{ without its :} runs to the end.
  assert.deepEqual(fromText("a\n\n  b\n\nc\n"), ["a\n\n  b", "c"]);
  assert.deepEqual(fromText(":{\nx\n:}\n:{\ny\nz"), ["x", "y\nz"]);
  // The lines each is written on, for its number in the gutter and for
  // tinting an unknown command.
  assert.deepEqual(readText("a\n  b\n\n:{\nc\n:}\nd\n:{\ne").map((c) => [c.line, c.end]), [[0, 2], [3, 6], [6, 7], [7, 9]]);
  // Commands as the driver takes them, abbreviated as GHCi's.
  for (const known of [":t x", ":type x", ":k Maybe", ":i Int", ":bro Data.List", ":se -XMagicHash", ":uns +t", "1 + 1", " :t x"]) {
    assert.equal(unknownCommand(known), false, known);
  }
  for (const unknown of [":", ":b Data.List", ":s +t", ":un +t", ":q", ":reload", ":e", ":type2 x", ":tx\n  y"]) {
    assert.equal(unknownCommand(unknown), true, unknown);
  }
});

await test("a type error has a span, a code and the parser's dump", async () => {
  const r = await ghc.load(main("main :: IO ()\nmain = putStrLn (1 :: Int)\n"), [...allStages, "-ddump-tc-trace"]);
  assert.equal(r.ok, false);
  assert.equal(r.hasMain, false);
  assert.equal(r.diagnostics.length, 1);
  assert.deepEqual(r.diagnostics[0], {
    ...r.diagnostics[0],
    file: "Main.hs",
    start: { line: 2, column: 18 },
    end: { line: 2, column: 26 },
    severity: "error",
    code: 83865,
  });
  assert.doesNotMatch(r.diagnostics[0].message, /Main\.hs:/);
  assert.match(r.messages, /Couldn't match type/);
  assert.match(r.messages, /\^\^\^\^\^\^\^\^/); // the source excerpt
  // GHC dumps the renamed AST only once type checking succeeds; the trace
  // is of the typechecker's work, failed or not.
  assert.deepEqual(Object.keys(r.dumps["Main.hs"]), ["-ddump-parsed-ast", "-ddump-tc-trace"]);
});

await test("the page's default flags: Core for reading", async () => {
  const r = await ghc.load(example, defaultFlags);
  assert.equal(r.ok, true, r.messages);
  assert.deepEqual(Object.keys(r.dumps["Main.hs"]), ["-ddump-simpl"]);
  // No uniques. The Typeable bindings stay, as programs need them.
  assert.match(r.dumps["Main.hs"]["-ddump-simpl"], /\$trModule/);
  assert.doesNotMatch(r.dumps["Main.hs"]["-ddump-simpl"], /_[a-z][A-Za-z0-9]{2,}\b/);
});

await test("GHC says which flags the picked ones turn on", async () => {
  const offered = [...dumpFlagGroups.flatMap((g) => g.flags), ...suppressFlags, ...otherFlags];
  assert.deepEqual(await ghc.flagStates(offered, []), { ok: true, on: {}, off: {} });
  const all = await ghc.flagStates(offered, ["-dsuppress-all"]);
  assert.equal(all.on["-dsuppress-coercions"], "-dsuppress-all");
  assert.equal(all.on["-dsuppress-type-signatures"], "-dsuppress-all");
  // Not uniques: -dsuppress-all leaves them, as GHC's documentation says.
  assert.equal(all.on["-dsuppress-uniques"], undefined);
  // Not itself.
  assert.equal(all.on["-dsuppress-all"], undefined);
  // Picked or not, a flag that a picked one implies is on by it.
  const both = await ghc.flagStates(offered, ["-dsuppress-all", "-dsuppress-coercions"]);
  assert.equal(both.on["-dsuppress-coercions"], "-dsuppress-all");
  assert.deepEqual((await ghc.flagStates(offered, ["-ddump-tc-trace"])).on, { "-ddump-cs-trace": "-ddump-tc-trace" });
  assert.deepEqual(await ghc.flagStates(offered, ["-ddump-nonsense"]), { ok: false });
});

await test("a load's flags pick its dumps, and are for that load only", async () => {
  const flags = ["-ddump-rn-trace", "-ddump-tc-trace", "-ddump-ds", "-ddump-bcos", "-dsuppress-uniques", "-dno-typeable-binds"];
  const r = await ghc.load(main("data T = T deriving Show\nmain :: IO ()\nmain = print T\n"), flags);
  assert.equal(r.ok, true, r.messages);
  // -ddump-tc-trace turns on -ddump-cs-trace too, whose output is within it.
  assert.deepEqual(Object.keys(r.dumps["Main.hs"]), ["-ddump-rn-trace", "-ddump-tc-trace", "-ddump-ds", "-ddump-bcos"]);
  assert.match(r.dumps["Main.hs"]["-ddump-tc-trace"], /tcExtendKindEnvList/);
  assert.match(r.dumps["Main.hs"]["-ddump-tc-trace"], /solveSimpleWanteds/);
  // A trace's pieces have no headers; the desugarer's dump has one.
  assert.doesNotMatch(r.dumps["Main.hs"]["-ddump-tc-trace"], /^====/m);
  assert.match(r.dumps["Main.hs"]["-ddump-ds"], /^==================== Desugar/m);
  // Suppressed: no uniques (main_r1Ab); no Typeable bindings ($tcT).
  assert.doesNotMatch(r.dumps["Main.hs"]["-ddump-ds"], /main_[a-zA-Z0-9]+\b/);
  assert.doesNotMatch(r.dumps["Main.hs"]["-ddump-ds"], /\$tcT\b/);
  // The next load has the session's flags again.
  const next = await ghc.load(main("main :: IO ()\nmain = pure ()\n"));
  assert.deepEqual(next.dumps, {});
  // Hovers don't need -ddump-rn-ast.
  assert.ok(next.idents["Main.hs"].some((i) => i[4] === "main" && i[6] === "IO ()"));
  // Every dump that the page offers is one (as -ddump-to-file would write
  // to a file), given a module with what it is about.
  const rich = main([
    "{-# LANGUAGE TemplateHaskell #-}",
    "import Language.Haskell.TH (litE, integerL)",
    "data T = A | B deriving (Show, Eq)",
    "class C a where c :: a -> Int",
    "instance C T where c _ = 1",
    '{-# RULES "c/T" forall x. c (x :: T) = 2 #-}',
    "f :: Int -> Int",
    "f x = x + $(litE (integerL 1))",
    "main :: IO ()",
    "main = do",
    "  line <- getLine",
    "  print (map f [1, 2], A == B, c A, length line)",
    "",
  ].join("\n"));
  for (const flag of dumpFlagGroups.flatMap((g) => g.flags)) {
    const r = await ghc.load(rich, [flag]);
    assert.equal(r.ok, true, `${flag}: ${r.messages.slice(0, 1000)}`);
    assert.ok(r.dumps["Main.hs"]?.[flag], `${flag} makes no dump`);
  }
  // Every flag that the page offers, GHC takes.
  const every = [...dumpFlagGroups.flatMap((g) => g.flags), ...suppressFlags, ...otherFlags];
  const all = await ghc.load(main("main :: IO ()\nmain = pure ()\n"), every);
  assert.equal(all.ok, true, all.messages.slice(0, 2000));
  // A flag GHC doesn't take fails the load, with GHC's message.
  const bad = await ghc.load(main("main :: IO ()\nmain = pure ()\n"), ["-ddump-nonsense"]);
  assert.equal(bad.ok, false);
  assert.match(bad.messages, /nonsense/);
});

await test("a parse error has no dumps", async () => {
  const r = await ghc.load(main("main = (\n"), allStages);
  assert.equal(r.ok, false);
  assert.deepEqual(r.dumps, {});
  assert.equal(r.diagnostics[0].code, 58481);
});

await test("a warning doesn't stop the load", async () => {
  const r = await ghc.load(main("{-# OPTIONS_GHC -Wunused-top-binds #-}\nmain :: IO ()\nmain = pure ()\nunused :: Int\nunused = 1\n"));
  assert.equal(r.ok, true, r.messages);
  assert.equal(r.diagnostics.length, 1);
  assert.equal(r.diagnostics[0].severity, "warning");
  assert.equal(r.diagnostics[0].code, 40910);
});

await test("modules in folders and .hs-boot files load", async () => {
  const r = await ghc.load([
    { name: "Main.hs", source: "import Data.Shape\nmain :: IO ()\nmain = print sides\n" },
    { name: "Data/Shape.hs", source: "module Data.Shape where\nimport {-# SOURCE #-} Data.Square (square)\nunit, sides :: Int\nunit = 1\nsides = square\n" },
    { name: "Data/Square.hs-boot", source: "module Data.Square where\nsquare :: Int\n" },
    { name: "Data/Square.hs", source: "module Data.Square where\nimport Data.Shape (unit)\nsquare :: Int\nsquare = 4 * unit\n" },
  ]);
  assert.equal(r.ok, true, r.messages);
  assert.equal((await ghc.run("")).stdout, "4\n");
});

await test("a file whose path spells a module's name must hold that module; another, any", async () => {
  // As in a Cabal package: Data/Shape.hs is Data.Shape, found by searching.
  const wrong = await ghc.load([
    { name: "Main.hs", source: "import Data.Shape\nmain :: IO ()\nmain = print sides\n" },
    { name: "Data/Shape.hs", source: "module Data.Other where\nsides :: Int\nsides = 4\n" },
  ]);
  assert.equal(wrong.ok, false);
  assert.deepEqual(wrong.diagnostics.map((d) => [d.file, d.code]), [["Data/Shape.hs", 28623]]);
  assert.match(wrong.messages, /File name does not match module name/);
  // As with `ghc main.hs data/shape.hs`: a path that spells no module's
  // name may hold any module, and so may its .hs-boot file.
  const free = await ghc.load([
    { name: "main.hs", source: "import Data.Shape\nmain :: IO ()\nmain = print sides\n" },
    { name: "data/shape.hs", source: "module Data.Shape where\nimport {-# SOURCE #-} Data.Square (square)\nunit, sides :: Int\nunit = 1\nsides = square\n" },
    { name: "data/square.hs-boot", source: "module Data.Square where\nsquare :: Int\n" },
    { name: "data/square.hs", source: "module Data.Square where\nimport Data.Shape (unit)\nsquare :: Int\nsquare = 4 * unit\n" },
  ]);
  assert.equal(free.ok, true, free.messages);
  assert.equal((await ghc.run("")).stdout, "4\n");
});

await test("a program can use containers", async () => {
  const r = await ghc.load(main("import qualified Data.Map as M\nmain :: IO ()\nmain = print (M.toList (M.fromListWith (+) [(1, 1), (2, 1), (1, 1 :: Int)]))\n"));
  assert.equal(r.ok, true, r.messages);
  assert.equal((await ghc.run("")).stdout, "[(1,2),(2,1)]\n");
});

await hackageTest("a program can use packages from Hackage", async () => {
  const r = await ghc.load(main(`import Control.Lens
import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HM
import qualified Data.Vector as V
import Test.QuickCheck (quickCheckWith, stdArgs, maxSuccess)

main :: IO ()
main = do
  print (V.sum (V.enumFromTo 1 (10 :: Int)))
  print (over _2 (+ 1) ("lens", 41 :: Int))
  print (A.encode (HM.fromList [("ghc" :: String, 9.14 :: Double)]))
  quickCheckWith stdArgs { maxSuccess = 20 } (\\xs -> reverse (reverse xs) == (xs :: [Int]))
`));
  assert.equal(r.ok, true, r.messages);
  const run = await ghc.run("");
  assert.equal(run.stderr, "");
  assert.equal(run.stdout, '55\n("lens",42)\n"{\\"ghc\\":9.14}"\n+++ OK, passed 20 tests.\n');
});

await hackageTest("Template Haskell from a Hackage package runs", async () => {
  const r = await ghc.load(main(`{-# LANGUAGE TemplateHaskell #-}
import Control.Lens

data Point = Point { _x :: Int, _y :: Int } deriving Show
makeLenses ''Point

main :: IO ()
main = print (Point 1 2 & x .~ 3)
`));
  assert.equal(r.ok, true, r.messages);
  assert.equal((await ghc.run("")).stdout, "Point {_x = 3, _y = 2}\n");
});

await hackageTest("singletons, with its Template Haskell and its Prelude", async () => {
  const r = await ghc.load(main(`{-# LANGUAGE DataKinds, GADTs, TemplateHaskell, TypeFamilies, UndecidableInstances #-}
import Data.Singletons
import Data.Singletons.TH (genSingletons)
import Data.Bool.Singletons (SBool (..), sNot)

data Nat = Z | S Nat deriving Show
$(genSingletons [''Nat])

main :: IO ()
main = do
  print (fromSing (SS (SS SZ)))
  print (fromSing (sNot STrue))
`));
  assert.equal(r.ok, true, r.messages);
  assert.equal((await ghc.run("")).stdout, "S (S Z)\nFalse\n");
});

await test("the boot packages left out before are there", async () => {
  assert.equal(await ghci("import Distribution.Version"), "");
  assert.equal(await ghci("import Distribution.Pretty"), "");
  assert.equal(await ghci("prettyShow (mkVersion [9, 14])"), "\"9.14\"\n");
});

await test("an exception gives a non-zero exit code, and GHC carries on", async () => {
  assert.equal((await ghc.load(main("main :: IO ()\nmain = putStr \"partial\" >> error \"boom\"\n"))).ok, true);
  const r = await ghc.run("");
  assert.equal(r.exitCode, 1);
  assert.equal(r.stdout, "partial");
  assert.match(r.stderr, /boom/);
  assert.equal((await ghc.run("")).stdout, "partial");
});

await test("exitWith sets the exit code", async () => {
  assert.equal((await ghc.load(main("import System.Exit\nmain :: IO ()\nmain = exitWith (ExitFailure 3)\n"))).ok, true);
  assert.equal((await ghc.run("")).exitCode, 3);
});

await test("output streams in as it is written", async () => {
  assert.equal((await ghc.load(main('import System.IO\nmain :: IO ()\nmain = putStrLn "one" >> hPutStrLn stderr "two" >> putStr "three"\n'))).ok, true);
  streamed = [];
  const r = await ghc.run("");
  assert.deepEqual(r, { exitCode: 0, stdout: "one\nthree", stderr: "two\n", omitted: 0 });
  // In the order written, consecutive writes to a stream merged.
  const writes = [];
  for (const { stream, text } of streamed) {
    if (writes.at(-1)?.[0] === stream) writes.at(-1)[1] += text;
    else writes.push([stream, text]);
  }
  assert.deepEqual(writes, [["stdout", "one\n"], ["stderr", "two\n"], ["stdout", "three"]]);
  assert.equal(await ghci("import System.IO"), "");
  const { output, omitted } = await ghc.ghci('putStrLn "four" >> hPutStrLn stderr "five"');
  assert.deepEqual({ output, omitted }, { output: "four\nfive\n", omitted: 0 });
});

await test("output beyond the limit is counted, not kept, and stderr has its own", async () => {
  assert.equal((await ghc.load(main(`import System.IO\nmain :: IO ()\nmain = putStr (replicate ${outputLimit + 1000} 'x') >> hPutStrLn stderr "done"\n`))).ok, true);
  const r = await ghc.run("");
  assert.equal(r.stdout.length, outputLimit);
  assert.equal(r.omitted, 1000);
  assert.equal(r.stderr, "done\n");
});

await test("a program that loops can be interrupted, and GHC carries on", async () => {
  assert.equal((await ghc.load(main('main :: IO ()\nmain = putStrLn "counting" >> print (length [1 :: Integer ..])\n'))).ok, true);
  const run = ghc.run("");
  setTimeout(() => ghc.interrupt(), 300);
  const r = await run;
  assert.equal(r.stdout, "counting\n");
  assert.equal(r.stderr, "Interrupted.\n");
  assert.equal(r.exitCode, 130);
  assert.equal((await ghc.load(main('main :: IO ()\nmain = putStrLn "after"\n'))).ok, true);
  assert.equal((await ghc.run("")).stdout, "after\n");
});

await test("a GHCi line that loops can be interrupted, and GHCi carries on", async () => {
  const line = ghci("length [1 :: Integer ..]");
  setTimeout(() => ghc.interrupt(), 300);
  assert.equal(await line, "Interrupted.\n");
  assert.equal(await ghci("1 + 1"), "2\n");
});

await test("GHCi works in the context of the load", async () => {
  assert.equal((await ghc.load(example)).ok, true);
  assert.equal(await ghci(":t map"), "map :: (a -> b) -> [a] -> [b]\n");
  assert.equal(await ghci("area (Rect 2 5)"), "10.0\n");
  assert.equal(await ghci("let x = 41"), "");
  assert.equal(await ghci("x + 1"), "42\n");
  assert.equal(await ghci("import Data.Char"), "");
  assert.equal(await ghci('map toUpper "ghc"'), '"GHC"\n');
  assert.equal(await ghci(":k Maybe"), "Maybe :: * -> *\n");
  assert.match(await ghci("True && 'x'"), /error: \[GHC-83865\]/);
});

await test("a notebook cell preserves layout across multiple equations and blank lines", async () => {
  const cell = `fib :: Int -> Int

fib 0 = 0
fib 1 = 1
fib n =
  fib (n-1)
    + fib (n-2)
`;
  assert.deepEqual(fromText(`:{\n${cell}\n:}`), [cell]);
  assert.equal(await ghci(cell), "");
  assert.equal(await ghci("fib 10"), "55\n");
});

await test("imports apply to declarations in the same cell and to later cells", async () => {
  const cell = `import qualified Data.Char as C
import Data.List (intercalate)
shout = map C.toUpper`;
  assert.equal(await ghci(cell), "");
  assert.equal(await ghci('intercalate " " (map shout ["hi", "there"])'), '"HI THERE"\n');
  assert.equal(await ghci("C.toLower 'A'"), "'a'\n");
  assert.equal(await ghci("(a, b) = (40, 2)"), "");
  assert.equal(await ghci("a + b"), "42\n");
});

await test("a lone binding warns about shadowing just like an explicit let", async () => {
  assert.equal(await ghci("{-# OPTIONS_GHC -Wname-shadowing #-}\nshadowed = 1 :: Int"), "");
  assert.match(await ghci("shadowed = 2 :: Int"), /-Wname-shadowing/);
  assert.match(await ghci("let shadowed = 3 :: Int"), /-Wname-shadowing/);
  await ghc.reset();
});

await test("a cell's LANGUAGE pragma also applies to later cells", async () => {
  assert.equal(await ghci("{-# LANGUAGE MagicHash #-}\nx# = 'a'"), "");
  assert.equal(await ghci("x#"), "'a'\n");
  await ghc.reset();
});

await test(":info and :browse, and their shorthands", async () => {
  assert.equal(await ghci(":info area"), "area :: Shape -> Double \t-- Defined at Shapes.hs:6:1\n");
  const shape = await ghci(":i Shape");
  assert.match(shape, /^data Shape = Circle Double \| Rect Double Double$/m);
  assert.equal(await ghci(":i Circle"), shape.replace("Rect Double Double", "...").replace(":3:1", ":3:14"));
  assert.match(await ghci(":i ++"), /^infixr 5 \+\+$/m);
  assert.match(await ghci(":i nope"), /Not in scope: ‘nope’/);
  assert.equal(
    await ghci(":bro Shapes"),
    "type Shape :: *\ndata Shape = Circle Double | Rect Double Double\n" +
      "area :: Shape -> Double\nshapes :: [Shape]\n",
  );
  assert.equal(await ghci(":browse"), "main :: IO ()\n");
  assert.match(await ghci(":browse Data.Maybe"), /^fromMaybe :: a -> Maybe a -> a$/m);
  assert.match(await ghci(":browse No.Such"), /Could not find module/);
  // :b is :break in GHCi.
  assert.equal(await ghci(":b Shapes"), "unknown command: :b\n");
});

await test("reset forgets GHCi's bindings", async () => {
  await ghci("let y = 1");
  await ghc.reset();
  assert.match(await ghci("y"), /Variable not in scope: y/);
  assert.equal(await ghci("area (Circle 0)"), "0.0\n");
});

await test(":set and :unset GHCi's options", async () => {
  assert.equal((await ghc.load(example)).ok, true);
  assert.match(await ghci(":set"), /^options currently set: none\.\nbase language is: /);
  assert.equal(await ghci(":set +t"), "");
  assert.equal(await ghci("1 + 1"), "2\nit :: Integer\n");
  assert.equal(await ghci("let z = area (Circle 0)"), "z :: Double\n");
  assert.match(await ghci(":se"), /^options currently set: \+t$/m);
  assert.equal(await ghci(":uns +t"), "");
  assert.equal(await ghci("1 + 1"), "2\n");
  assert.equal(await ghci(":set +s"), "");
  assert.match(await ghci("1 + 1"), /^2\n\(\d+\.\d\d secs, [\d,]+ bytes\)\n$/);
  assert.equal(await ghci(":unset +s"), "");
  assert.equal(await ghci(":set +x"), "unknown option: 'x'\n");
  assert.equal(await ghci(":set +m"), "+m isn't supported in the notebook\n");
  // :s is :script in GHCi.
  assert.equal(await ghci(":s +t"), "unknown command: :s\n");
});

await test(":set and :unset the notebook's flags", async () => {
  assert.equal(await ghci(":t id"), "id :: a -> a\n");
  assert.equal(await ghci(":set -fprint-explicit-foralls"), "");
  assert.equal(await ghci(":t id"), "id :: forall a. a -> a\n");
  assert.match(await ghci(":set"), /^  -fprint-explicit-foralls$/m);
  assert.equal(await ghci(":unset -fprint-explicit-foralls"), "");
  assert.equal(await ghci(":t id"), "id :: a -> a\n");
  // Lines are parsed with the extensions set.
  assert.equal(await ghci(":set -XMagicHash"), "");
  assert.equal(await ghci("let x# = 'a'"), "");
  assert.equal(await ghci("x#"), "'a'\n");
  assert.equal(await ghci(":unset -XMagicHash"), "");
  assert.match(await ghci("let y# = 'b'"), /error/);
  // A line's dumps are in its output, where GHC makes them: the renamer's
  // before the type error.
  assert.equal(await ghci(":set -ddump-rn-ast"), "");
  assert.match(await ghci("True && 'x'"), /^\n*==================== Renamer ====================\n[^]*error: \[GHC-83865\]/);
  await ghc.reset();
  assert.equal(await ghci(":set -ddump-ds"), "");
  assert.match(await ghci("1 + 1"), /^\n*==================== [^]*\n2\n$/);
  assert.match(await ghci(":set -fno-such-flag"), /^unrecognised flag: -fno-such-flag$/m);
  assert.equal(await ghci(":unset -Wall"), "don't know how to reverse -Wall\n");
  assert.equal(await ghci(":set -package containers"), "package flags can't be set in the notebook\n");
  // -ddump-ds can't be unset.
  await ghc.reset();
});

await test(":set args and prog take the place of the inputs", async () => {
  assert.equal(await ghci("import System.Environment"), "");
  assert.equal(await ghci(':set args a "b c"'), "");
  assert.equal((await ghc.ghci("getArgs", "", ["x"], [])).output, '["a","b c"]\n');
  assert.equal(await ghci(":set prog demo"), "");
  assert.equal(await ghci("getProgName"), '"demo"\n');
  assert.equal(await ghci(":unset args"), "");
  assert.equal((await ghc.ghci("getArgs", "", ["x"], [])).output, '["x"]\n');
});

await test("a load and a reset forget what :set set", async () => {
  await ghci(":set +t -fprint-explicit-foralls");
  await ghc.reset();
  assert.equal(await ghci("1 + 1"), "2\n");
  assert.equal(await ghci(":t id"), "id :: a -> a\n");
  await ghci(":set +t -fprint-explicit-foralls");
  assert.equal((await ghc.load(example)).ok, true);
  assert.equal(await ghci("1 + 1"), "2\n");
  assert.equal(await ghci(":t id"), "id :: a -> a\n");
});

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
console.log("all passed");
