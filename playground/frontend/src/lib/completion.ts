// Completion in the notebook, as GHCi's Tab does it (ghciCompleteWord in
// ghc/GHCi/UI.hs): a command after a lone `:`; a module after `import` or
// `:browse`; a flag or an option after `:set` or `:unset`; otherwise a name
// in scope. The candidates come with each successful load
// (completionsJSON in driver/Playground.hs), the flags with GHC's boot
// (ghcFlags), and are matched here.

export interface Completions {
  // Every name in scope, and qualified (Prelude.map) as imported.
  names: string[];
  // The modules that can be imported, the loaded ones first.
  modules: string[];
  // GHC's flags that aren't deprecated, the same for every load.
  flags: string[];
}

// The notebook's commands (ghci in driver/Playground.hs), and :reload and
// :edit, which the notebook handles itself.
const commands = [":type", ":kind", ":info", ":browse", ":set", ":unset", ":reload", ":edit"];

// As GHCi's commands take a prefix of their name: :t, :i, :bro (not :b).
const command = (word: string, name: string, shortest: number) =>
  word.length - 1 >= shortest && name.startsWith(word.slice(1));

// Whether a cell is a command that the driver doesn't know, and answers
// with "unknown command": as it reads one, by its first word. :reload and
// :edit are too, as cells: the notebook takes them only as they are typed.
export function unknownCommand(cell: string): boolean {
  if (!cell.startsWith(":")) return false;
  const [word] = cell.split(/\s/, 1);
  return !driverCommands.some(([name, shortest]) => command(word, name, shortest));
}
const driverCommands: [string, number][] = [["type", 1], ["kind", 1], ["info", 1], ["browse", 3], ["set", 2], ["unset", 3]];

const symbol = "[!#$%&*+./<=>?@\\\\^|~:-]";
// A word that is qualified, or will be (Map.); a name that is (Map.insert,
// Prelude..).
const qualifiedWord = /^(?:[A-Z][\w']*\.)+/;
const qualifiedName = /^(?:[A-Z][\w']*\.)+./;
// The name before the caret: an identifier or an operator, either of which
// may be qualified (Map.insert, Map.!).
const identifierBefore = /(?:[A-Z][\w']*\.)*[\w']*$/;
const operatorBefore = new RegExp(`(?:[A-Z][\\w']*\\.)*${symbol}+$`);
const symbolBefore = new RegExp(`${symbol}$`);
const moduleBefore = /[\w'.]*$/;
const reversible = /^-(?:f(?!no-)|X(?!No[A-Z]))/;

// The candidates, each kind shortest first, then alphabetically, so that
// the first that starts with a word is the one suggested. Each is made
// from its list once, when first wanted: a GHCi line brings new names,
// but the modules and the flags stay those of the load.
const byLength = (a: string, b: string) => a.length - b.length || (a < b ? -1 : a > b ? 1 : 0);
function once<T>(make: (list: string[]) => T): (list: string[]) => T {
  const made = new WeakMap<string[], T>();
  return (list) => {
    if (!made.has(list)) made.set(list, make([...new Set(list)].sort(byLength)));
    return made.get(list)!;
  };
}
// Names unqualified and qualified apart, as an unqualified word matches
// only the former.
const names = once((sorted) => ({
  unqualified: sorted.filter((n) => !qualifiedName.test(n)),
  qualified: sorted.filter((n) => qualifiedName.test(n)),
}));
const modules = once((sorted) => sorted);
// What :set and :unset complete: GHCi's options and GHC's flags; :unset
// only the flags that it can undo (-ffoo by -fno-foo, -XFoo by -XNoFoo),
// which aren't undoing one already.
const settings = once((sorted) => ({
  set: ["+s", "+t", ...sorted],
  unset: ["+s", "+t", ...sorted.filter((f) => reversible.test(f))],
}));

// What would complete the word that `before` (the cell's text up to the
// caret) ends with: the rest of the shortest candidate that it starts, or
// null if there is none, or the word is whole already.
export function suggest(before: string, completions: Completions | null): string | null {
  if (!completions || inLiteralOrComment(before)) return null;
  const start = before.trimStart();
  const [first = ""] = start.split(/\s/, 1);
  const inFirstWord = !/\s/.test(start);

  let word: string;
  let pool: string[];
  if (first.startsWith(":") && inFirstWord) {
    [word, pool] = [first, commands];
  } else if ((first.startsWith(":") && command(first, "browse", 3)) || (first === "import" && !inFirstWord)) {
    [word, pool] = [moduleBefore.exec(before)![0], modules(completions.modules)];
  } else if (first.startsWith(":") && (command(first, "set", 2) || command(first, "unset", 3))) {
    // The arguments so far, the last being the word at the caret.
    const args = start.slice(first.length).trimStart().split(/\s+/);
    // What follows `:set args` and `:set prog` is the program's.
    if (args.length > 1 && ["args", "prog"].includes(args[0])) return null;
    word = args.at(-1)!;
    const s = settings(completions.flags);
    pool = command(first, "unset", 3) ? s.unset : s.set;
    // Before the first argument, also `args` and `prog`, which no option
    // or flag starts as.
    if (args.length === 1) pool = ["args", "prog", ...pool];
  } else if (first.startsWith(":") && !["type", "kind", "info"].some((name) => command(first, name, 1))) {
    return null;
  } else {
    word = (symbolBefore.test(before) ? operatorBefore : identifierBefore).exec(before)![0];
    const n = names(completions.names);
    pool = qualifiedWord.test(word) ? n.qualified : n.unqualified;
  }
  if (word === "") return null;
  const match = pool.find((candidate) => candidate.startsWith(word));
  return match && match !== word ? match.slice(word.length) : null;
}

// Whether the end of `text` is in a string, a character or a comment, where
// nothing is completed.
function inLiteralOrComment(text: string): boolean {
  let i = 0;
  while (i < text.length) {
    const c = text[i];
    if (c === '"') {
      i++;
      while (i < text.length && text[i] !== '"') i += text[i] === "\\" ? 2 : 1;
      if (i >= text.length) return true;
    } else if (c === "'" && !/[\w']/.test(text[i - 1] ?? "")) {
      // A character, not a prime in a name ('a', '\n').
      const literal = /^'(?:\\[^']*|[^'\\])'/.exec(text.slice(i));
      if (literal) i += literal[0].length - 1;
      else if (/^'(?:\\[^']*|[^'\\])?$/.test(text.slice(i))) return true;
    } else if (text.startsWith("--", i) && /^--+(?![!#$%&*+./<=>?@\\^|~:])/.test(text.slice(i))) {
      const end = text.indexOf("\n", i);
      if (end < 0) return true;
      i = end;
    } else if (text.startsWith("{-", i)) {
      const end = text.indexOf("-}", i + 2);
      if (end < 0) return true;
      i = end + 1;
    }
    i++;
  }
  return false;
}
