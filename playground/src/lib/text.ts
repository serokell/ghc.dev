// The parts of a message, null where there is none: one part shown alone is
// plain ("Compiled in 0.1 s"), and two or more shown together are
// sentences, each ended with a period unless it already has one
// ("Running…"). The parts are written without their periods.
export function sentences(parts: (string | null)[]): (string | null)[] {
  const several = parts.filter((part) => part !== null).length > 1;
  return parts.map((part) => (part !== null && several && !/[.…!?]$/.test(part) ? `${part}.` : part));
}
