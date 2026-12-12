// Completion in the notebook, as GHCi's Tab does it (ghciCompleteWord in
// ghc/GHCi/UI.hs): a command after a lone `:`; a module after `import` or
// `:browse`; otherwise a name in scope. The candidates come with each
// successful load (completionsJSON in driver/Playground.hs), and are
// matched here.

export interface Completions {
  // Every name in scope, and qualified (Prelude.map) as imported.
  names: string[];
  // The modules that can be imported, the loaded ones first.
  modules: string[];
}

// The notebook's commands (ghci in driver/Playground.hs), and :reload,
// which the notebook handles itself.
const commands = [":type", ":kind", ":info", ":browse", ":reload"];

// As GHCi's commands take a prefix of their name: :t, :i, :bro (not :b).
const command = (word: string, name: string, shortest: number) =>
  word.length - 1 >= shortest && name.startsWith(word.slice(1));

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

// The candidates, made once for each load's completions: names unqualified
// and qualified apart, as an unqualified word matches only the former; and
// each kind shortest first, then alphabetically, so that the first that
// starts with a word is the one suggested.
interface Candidates {
  unqualified: string[];
  qualified: string[];
  modules: string[];
}
const made = new WeakMap<Completions, Candidates>();
const byLength = (a: string, b: string) => a.length - b.length || (a < b ? -1 : a > b ? 1 : 0);
function candidates(completions: Completions): Candidates {
  let c = made.get(completions);
  if (!c) {
    const names = [...new Set(completions.names)].sort(byLength);
    c = {
      unqualified: names.filter((n) => !qualifiedName.test(n)),
      qualified: names.filter((n) => qualifiedName.test(n)),
      modules: [...new Set(completions.modules)].sort(byLength),
    };
    made.set(completions, c);
  }
  return c;
}

// What would complete the word that `before` (the cell's text up to the
// caret) ends with: the rest of the shortest candidate that it starts, or
// null if there is none, or the word is whole already.
export function suggest(before: string, completions: Completions | null): string | null {
  if (!completions || inLiteralOrComment(before)) return null;
  const c = candidates(completions);
  const start = before.trimStart();
  const [first = ""] = start.split(/\s/, 1);
  const inFirstWord = !/\s/.test(start);

  let word: string;
  let pool: string[];
  if (first.startsWith(":") && inFirstWord) {
    [word, pool] = [first, commands];
  } else if ((first.startsWith(":") && command(first, "browse", 3)) || (first === "import" && !inFirstWord)) {
    [word, pool] = [moduleBefore.exec(before)![0], c.modules];
  } else if (first.startsWith(":") && !["type", "kind", "info"].some((name) => command(first, name, 1))) {
    return null;
  } else {
    word = (symbolBefore.test(before) ? operatorBefore : identifierBefore).exec(before)![0];
    pool = qualifiedWord.test(word) ? c.qualified : c.unqualified;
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
