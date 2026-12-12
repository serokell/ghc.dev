// GHC's error codes (GHC-83865), each documented at errors.haskell.org.

// As GHC prints it: five digits at least.
export function codeName(code: number): string {
  return `GHC-${String(code).padStart(5, "0")}`;
}

export function codeUrl(name: string): string {
  return `https://errors.haskell.org/messages/${name}/`;
}

// Text in pieces: the [GHC-nnnnn] in message headers, and what is between.
export function splitCodes(text: string): { text: string; code?: string }[] {
  const pieces: { text: string; code?: string }[] = [];
  let at = 0;
  for (const m of text.matchAll(/\[(GHC-\d+)\]/g)) {
    if (m.index > at) pieces.push({ text: text.slice(at, m.index) });
    pieces.push({ text: m[0], code: m[1] });
    at = m.index + m[0].length;
  }
  if (at < text.length) pieces.push({ text: text.slice(at) });
  return pieces;
}
