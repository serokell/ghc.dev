// The Inputs tab's arguments and environment, as typed: one per line. They
// are kept as typed (in links and storage too), and read when the program
// runs.

// One argument per line. A line left empty is an empty argument, but a
// final newline doesn't start one.
export function parseArgs(text: string): string[] {
  if (text === "") return [];
  const lines = text.split("\n");
  if (lines.at(-1) === "") lines.pop();
  return lines;
}

// One variable per line, as NAME=value; the value may be empty, or contain
// `=`. Empty lines are skipped. Lines with no `=`, or no name before it,
// are left out, and their numbers (from 1) are in `leftOut`.
export function parseEnv(text: string): { env: [string, string][]; leftOut: number[] } {
  const env: [string, string][] = [];
  const leftOut: number[] = [];
  text.split("\n").forEach((line, i) => {
    if (line === "") return;
    if (leftOutOfEnv(line)) leftOut.push(i + 1);
    else {
      const eq = line.indexOf("=");
      env.push([line.slice(0, eq), line.slice(eq + 1)]);
    }
  });
  return { env, leftOut };
}

// Whether a line of the environment is left out: it isn't empty, and has
// no `=` or no name before it.
export function leftOutOfEnv(line: string): boolean {
  return line !== "" && line.indexOf("=") <= 0;
}
