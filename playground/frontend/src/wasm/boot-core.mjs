// Booting GHC from the bundle, shared by the worker and the Node smoke test
// (tests/smoke.mjs), so that the test runs the code that the browser runs.
//
// The JS runtime (dyld.mjs and browser_wasi_shim.mjs, from the bundle's
// wasm/ directory) is passed in rather than imported: the worker loads it
// from the bundle at run time, and the test from the bundle on disk.

// Where the driver expects things; see driver/Playground.hs.
const libdir = "/ghc/lib";
const workDir = ["tmp", "work"];
const runDir = ["tmp", "run"];

// The most of a run's or a GHCi line's output that is kept, in characters,
// for each of stdout and stderr (so that an error survives a flood of
// output): a program that prints forever mustn't use up the page's memory.
// Output beyond it is only counted.
export const outputLimit = 4_000_000;

// Unpacks a .tgz stream, one layer of the rootfs, into an in-memory tree.
// Returns its root's contents, and the directory holding the Haskell
// libraries (the one with libHSrts*.so) if the layer has it, for dyld's
// search path. mergeLayers makes the rootfs of the layers.
//
// A server that sends the file with Content-Encoding: gzip gets it
// decompressed by the browser already, so this checks for gzip's magic
// bytes rather than trusting the name.
export async function extractTarGz(body, shim, onBytes) {
  let gzip = null;
  const sniffed = body.pipeThrough(
    new TransformStream({
      transform(chunk, controller) {
        gzip ??= chunk[0] === 0x1f && chunk[1] === 0x8b;
        onBytes?.(chunk.byteLength);
        controller.enqueue(chunk);
      },
    }),
  );
  const [probe, data] = sniffed.tee();
  const probeReader = probe.getReader();
  await probeReader.read();
  probeReader.cancel();
  const reader = (gzip ? data.pipeThrough(new DecompressionStream("gzip")) : data).getReader();

  // A queue of chunks, read from without concatenating them: the big .so
  // members would make concatenation quadratic.
  const chunks = [];
  let offset = 0;
  let buffered = 0;
  async function read(n) {
    while (buffered < n) {
      const { done, value } = await reader.read();
      if (done) break;
      chunks.push(value);
      buffered += value.byteLength;
    }
    if (buffered < n) return null;
    const out = new Uint8Array(n);
    let written = 0;
    while (written < n) {
      const chunk = chunks[0];
      const step = Math.min(chunk.byteLength - offset, n - written);
      out.set(chunk.subarray(offset, offset + step), written);
      written += step;
      offset += step;
      if (offset === chunk.byteLength) {
        chunks.shift();
        offset = 0;
      }
    }
    buffered -= n;
    return out;
  }

  const decoder = new TextDecoder();
  const string = (bytes) => {
    const end = bytes.indexOf(0);
    return decoder.decode(end === -1 ? bytes : bytes.subarray(0, end));
  };
  const octal = (bytes) => Number.parseInt(string(bytes).trim() || "0", 8);

  const root = new Map();
  let hsLibDir = null;
  let longName = null;
  for (;;) {
    const header = await read(512);
    if (header === null || header.every((b) => b === 0)) break;
    const size = octal(header.subarray(124, 136));
    const type = String.fromCharCode(header[156] || 48);
    const data = (await read(Math.ceil(size / 512) * 512)).subarray(0, size);

    if (type === "L") {
      // GNU: the next entry's name, too long for its header.
      longName = string(data);
      continue;
    }
    let name = longName ?? string(header.subarray(0, 100));
    longName = null;
    if (string(header.subarray(257, 263)) === "ustar") {
      const prefix = string(header.subarray(345, 500));
      if (prefix) name = `${prefix}/${name}`;
    }
    const parts = name.split("/").filter((p) => p !== "" && p !== ".");
    if (type === "5") {
      directory(shim, root, parts);
    } else if (type === "0") {
      directory(shim, root, parts.slice(0, -1)).set(parts.at(-1), new shim.File(data));
      if (/^libHSrts.*\.so$/.test(parts.at(-1))) {
        hsLibDir = "/" + parts.slice(0, -1).join("/");
      }
    }
  }
  return { root, hsLibDir };
}

// The rootfs of the layers that extractTarGz unpacked, in order: a later
// layer's file replaces an earlier one's.
export function mergeLayers(shim, layers) {
  const merge = (into, from) => {
    for (const [name, entry] of from) {
      const there = into.get(name);
      if (entry instanceof shim.Directory && there instanceof shim.Directory) merge(there.contents, entry.contents);
      else into.set(name, entry);
    }
  };
  const root = new Map();
  for (const layer of layers) merge(root, layer.root);
  const hsLibDir = layers.findLast((l) => l.hsLibDir !== null)?.hsLibDir;
  if (hsLibDir === undefined) throw new Error("the bundle has no libHSrts*.so");
  return { rootfs: new shim.PreopenDirectory("/", root), hsLibDir };
}

// The contents of the directory at `parts`, created if missing.
function directory(shim, root, parts) {
  let contents = root;
  for (const part of parts) {
    let entry = contents.get(part);
    if (!(entry instanceof shim.Directory)) {
      entry = new shim.Directory(new Map());
      contents.set(part, entry);
    }
    contents = entry.contents;
  }
  return contents;
}

// Links the driver with dyld and starts a GHC session. Returns the
// operations of the Compiler interface (frontend/src/lib/compiler.ts),
// minus timing.
//
// onOutput(stream, line): GHC's own stdout and stderr, for the console.
// onProgramOutput(stream, text, omitted): what a run or a GHCi line prints
// to "stdout" or "stderr", as it is written, up to outputLimit; omitted
// counts the characters beyond it.
export async function bootGhc({ shim, dyld, rootfs, hsLibDir, onOutput, onProgramOutput }) {
  const output = onOutput ?? (() => {});

  // The program's stdout and stderr, which the driver opens: devices that
  // pass on every write.
  let collected = null;
  const collect = (stream, text) => {
    if (collected === null || text === "") return;
    const room = Math.max(0, outputLimit - collected[stream].length);
    if (text.length > room) {
      collected.omitted += text.length - room;
      text = text.slice(0, room);
    }
    collected[stream] += text;
    collected.all += text;
    onProgramOutput?.(stream, text, collected.omitted);
  };
  class Device extends shim.File {
    constructor(stream) {
      super([]);
      this.stream = stream;
    }
    path_open() {
      const write = (bytes) => collect(this.stream, collected?.decoders[this.stream].decode(bytes, { stream: true }) ?? "");
      return { ret: 0, fd_obj: new shim.ConsoleStdout(write) };
    }
  }
  const run = directory(shim, rootfs.dir.contents, runDir);
  run.set("stdout", new Device("stdout"));
  run.set("stderr", new Device("stderr"));
  // Collects what `act` prints: stdout and stderr apart, and interleaved.
  const collecting = async (act) => {
    collected = {
      stdout: "",
      stderr: "",
      all: "",
      omitted: 0,
      decoders: { stdout: new TextDecoder(), stderr: new TextDecoder() },
    };
    try {
      const result = await act();
      for (const stream of ["stdout", "stderr"]) collect(stream, collected.decoders[stream].decode());
      return { result, ...collected };
    } finally {
      collected = null;
    }
  };

  const instance = await dyld.main({
    rpc: new dyld.DyLDBrowserHost({
      rootfs,
      stdout: (line) => output("stdout", line),
      stderr: (line) => output("stderr", line),
    }),
    searchDirs: ["/clib", hsLibDir],
    mainSoPath: "/libplayground.so",
    args: ["libplayground.so", "+RTS", "-c", "-RTS"],
    isIserv: false,
  });
  const driver = instance.exportFuncs;
  await driver.ghcInit(libdir);

  const encoder = new TextEncoder();
  const root = rootfs.dir.contents;
  const writeFile = (parts, text) => {
    directory(shim, root, parts.slice(0, -1)).set(parts.at(-1), new shim.File(encoder.encode(text)));
  };
  // A program's inputs: stdin as it is, the arguments (strings) and the
  // environment ([name, value] pairs) each ended by a NUL.
  const writeInputs = (stdin, args, env) => {
    writeFile([...runDir, "stdin"], stdin);
    writeFile([...runDir, "args"], args.map((a) => `${a}\0`).join(""));
    writeFile([...runDir, "env"], env.map(([name, value]) => `${name}=${value}\0`).join(""));
  };

  return {
    // modules: [{ name, source }], names relative to the work directory.
    // Every file is written, but GHC is given only the Haskell ones: the
    // others are for the program to read.
    // flags: for this load only (-ddump-tc-trace, say); the result's trace
    // has the dumps they make.
    async load(modules, flags = []) {
      directory(shim, root, workDir.slice(0, -1)).set(workDir.at(-1), new shim.Directory(new Map()));
      for (const { name, source } of modules) {
        writeFile([...workDir, ...name.split("/")], source);
      }
      // As isHaskellFile (lib/compiler.ts) has it: .hs and .hs-boot.
      const haskell = modules.filter((m) => /\.hs(-boot)?$/.test(m.name));
      return JSON.parse(await driver.ghcLoad(haskell.map((m) => m.name).join("\n"), flags.join("\n")));
    },
    // { stdout, stderr, exitCode, omitted }
    async run(stdin, args = [], env = []) {
      writeInputs(stdin, args, env);
      const { result, stdout, stderr, omitted } = await collecting(() => driver.ghcRun());
      return { ...JSON.parse(result), stdout, stderr, omitted };
    },
    // { output, omitted, names }: GHC's reply (errors, :type), then what
    // the line printed; and the names in scope after it, if it changed them
    // (else null). The line has the inputs that a run has, but its stdin
    // goes on from where the last line's stopped, as in GHCi: it starts
    // over when it changes, on reset and on load.
    async ghci(input, stdin = "", args = [], env = []) {
      writeInputs(stdin, args, env);
      const { result, all, omitted } = await collecting(() => driver.ghcGhci(input));
      const { reply, names } = JSON.parse(result);
      return { output: reply + all, omitted, names };
    },
    reset: () => driver.ghcReset(),
    // { ok, module: { name, start, end } | null }: a module's header, as
    // GHC parses it.
    header: async (source) => JSON.parse(await driver.ghcHeader(source)),
    // { ok, spans: [[kind, line, column, line, column, qualifier?]] }: what
    // a module is made of, for highlighting, as GHC parses it.
    highlight: async (source) => JSON.parse(await driver.ghcHighlight(source)),
    // { ok, on: { flag: by }, off: { flag: by | null } }: which of the
    // offered flags the selected ones turn on or off, as GHC parses them.
    flagStates: async (offered, selected) =>
      JSON.parse(await driver.ghcFlagStates(offered.join("\n"), selected.join("\n"))),
    // GHC's flags, for the notebook to complete after :set and :unset.
    flags: async () => (await driver.ghcFlags()).split("\n").filter((f) => f !== ""),
    // Interrupts a run or a GHCi line in progress. Call it while one of
    // those is awaited: it doesn't wait its turn.
    interrupt: () => driver.ghcInterrupt(),
  };
}
