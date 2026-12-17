// The notebook's cells as one text, to edit them all at once. Each
// unindented line starts a cell, and the indented (or blank) lines after it
// are part of it. A cell that can't be written so, as one with unindented
// lines after its first, goes between lines `:{` and `:}`, as in GHCi. A
// cell can't have a line `:}` of its own.
//
// fromText(toText(cells)) is the cells, for any cells without a line `:}`;
// toText(fromText(text)) is the text, for any text that toText writes.
// Other text is read as closely as it can be: blank lines at the end of a
// cell are dropped, a `:{` without its `:}` runs to the end, and `:{` and
// `:}` around a cell that doesn't need them are dropped once the text is
// read and written again.

const unindented = (line: string) => /^\S/.test(line);
const blank = (line: string) => line.trim() === "";

function writeCell(cell: string): string[] {
  const lines = cell.split("\n");
  const plain =
    unindented(lines[0]) && lines[0] !== ":{" && lines.slice(1).every((l) => !unindented(l)) && !blank(lines.at(-1)!);
  if (plain) return lines;
  return [":{", ...lines, ":}"];
}

export function toText(cells: string[]): string {
  return cells.flatMap(writeCell).join("\n");
}

export function fromText(text: string): string[] {
  return readText(text).map((c) => c.cell);
}

// The cells, each with the lines it is written on, from 0: from `line`
// (its `:{`, if it has one) to before `end` (after its `:}`), without the
// blank lines after it.
export function readText(text: string): { line: number; end: number; cell: string }[] {
  if (text === "") return [];
  const lines = text.split("\n");
  const cells: { line: number; end: number; cell: string }[] = [];
  let i = 0;
  while (i < lines.length) {
    if (lines[i] === ":{") {
      let end = i + 1;
      while (end < lines.length && lines[end] !== ":}") end++;
      cells.push({ line: i, end: Math.min(end + 1, lines.length), cell: lines.slice(i + 1, end).join("\n") });
      i = end + 1;
      continue;
    }
    // A line and the indented lines after it. Only the text's first lines,
    // or those right after a `:}`, can be indented themselves.
    const start = i++;
    while (i < lines.length && !unindented(lines[i])) i++;
    let end = i;
    while (end > start && blank(lines[end - 1])) end--;
    if (end > start) cells.push({ line: start, end, cell: lines.slice(start, end).join("\n") });
  }
  return cells;
}
