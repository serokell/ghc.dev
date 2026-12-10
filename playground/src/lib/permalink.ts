// Permalinks: the whole playground, in the URL's fragment. The fragment never
// reaches the server, so the length is limited only by the browser.
//
// The fragment is a version and a payload: `#v1.<payload>`, where the payload
// is the state as JSON, compressed with raw deflate and written in base64url.
// Once links are out there, a version's format never changes: a new format
// gets a new version, and the old ones are still read.
//
// The same state can be saved as a JSON snapshot, a file with its version
// as `format`.

export interface Shared {
  modules: { name: string; source: string }[];
  stdin: string;
  // The notebook's cells, as typed.
  notebook: string[];
  // The compiler's id ("9.14+packages").
  compiler: string;
  // The Inputs tab's arguments and environment, as typed.
  args: string;
  env: string;
  // The flags of every load (-ddump-*, -dsuppress-*), as applied.
  flags: string[];
}

const version = "v1";

export async function encode(shared: Shared): Promise<string> {
  const json = new TextEncoder().encode(JSON.stringify(shared));
  const compressed = await pipe(json, new CompressionStream("deflate-raw"));
  return `${version}.${toBase64Url(compressed)}`;
}

// The state in a fragment (without its `#`); null if there is none, and an
// Error if the fragment is from a link but can't be read.
export async function decode(fragment: string): Promise<Shared | Error | null> {
  const match = /^(v\d+)\.(.*)$/s.exec(fragment);
  if (!match) return null;
  const [, v, payload] = match;
  if (v !== version) return new Error(`The link is from another version of the playground (format ${v}).`);
  try {
    const json = await pipe(fromBase64Url(payload), new DecompressionStream("deflate-raw"));
    const shared = check(JSON.parse(new TextDecoder("utf-8", { fatal: true }).decode(json)));
    if (shared) return shared;
  } catch {
    // Damaged; reported below.
  }
  return new Error("The link is damaged: it may have been cut short when it was copied.");
}

// The state as a JSON snapshot, and back.
export function toFile(shared: Shared): string {
  return JSON.stringify({ format: version, ...shared }, null, 2) + "\n";
}

export function fromFile(text: string): Shared | Error {
  let value: unknown;
  try {
    value = JSON.parse(text);
  } catch {
    return new Error("The file isn't JSON.");
  }
  if (typeof value !== "object" || value === null) return new Error("The file isn't a JSON snapshot.");
  const { format, ...rest } = value as { format?: unknown };
  if (format !== version) {
    return new Error(typeof format === "string"
      ? `The JSON snapshot is from another version of the playground (format ${format}).`
      : "The file isn't a JSON snapshot.");
  }
  return check(rest) ?? new Error("The JSON snapshot is damaged.");
}

function check(value: unknown): Shared | null {
  const v = value as Shared;
  const isString = (s: unknown) => typeof s === "string";
  const ok =
    typeof v === "object" &&
    v !== null &&
    Array.isArray(v.modules) &&
    v.modules.length > 0 &&
    v.modules.every((m) => typeof m === "object" && m !== null && isString(m.name) && isString(m.source)) &&
    isString(v.stdin) &&
    Array.isArray(v.notebook) &&
    v.notebook.every(isString) &&
    isString(v.compiler) &&
    isString(v.args) &&
    isString(v.env) &&
    Array.isArray(v.flags) &&
    v.flags.every(isString);
  return ok ? v : null;
}

async function pipe(bytes: Uint8Array, stream: CompressionStream | DecompressionStream): Promise<Uint8Array> {
  const output = new Blob([bytes as BlobPart]).stream().pipeThrough(stream);
  return new Uint8Array(await new Response(output).arrayBuffer());
}

function toBase64Url(bytes: Uint8Array): string {
  let binary = "";
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
}

function fromBase64Url(text: string): Uint8Array {
  const binary = atob(text.replace(/-/g, "+").replace(/_/g, "/"));
  return Uint8Array.from(binary, (c) => c.charCodeAt(0));
}
