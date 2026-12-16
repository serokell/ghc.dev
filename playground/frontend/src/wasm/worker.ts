// The Web Worker that runs GHC. It downloads the bundle's rootfs layers (or
// takes them from the Cache API), unpacks them into memory, links GHC, and
// then answers
// requests from worker-client.svelte.ts one at a time.

// @ts-expect-error: plain JavaScript, shared with the Node smoke test.
import { bootGhc, extractTarGz, mergeLayers } from "./boot-core.mjs";
import { rootfsCache, type Call, type Calls, type Output, type Request, type Response, type ToClient, type ToWorker } from "./protocol";

const post = (message: ToClient) => self.postMessage(message);

// A rootfs layer, from the cache if it's there; total is its size if it
// isn't. Layer names are content addressed, so a cached response never goes
// stale, and the layers of compilers no longer on offer can be deleted.
async function fetchLayer(url: string, keep: string[]): Promise<{ body: ReadableStream<Uint8Array>; total: number | null }> {
  let cache: Cache | null = null;
  try {
    cache = await caches.open(rootfsCache);
    const cached = await cache.match(url);
    if (cached?.body) return { body: cached.body, total: null };
  } catch {
    // No Cache API, e.g. in a private window.
  }
  const response = await fetch(url);
  if (!response.ok || !response.body) {
    throw new Error(`Couldn't download GHC (${url}): HTTP ${response.status}`);
  }
  if (cache) {
    const c = cache;
    c.put(url, response.clone())
      .then(() => post({ type: "cached" }))
      .catch(() => {});
    c.keys()
      .then((keys) => keys.filter((k) => !keep.includes(k.url)).forEach((k) => c.delete(k)))
      .catch(() => {});
  }
  return { body: response.body, total: Number(response.headers.get("content-length") ?? 0) };
}

// What a run or a GHCi line printed, sent in batches: a program can write a
// character at a time, faster than the page could take messages.
let output: Output = { type: "output", writes: [], omitted: 0 };
let outputTimer: ReturnType<typeof setTimeout> | undefined;

function sendOutput() {
  clearTimeout(outputTimer);
  outputTimer = undefined;
  if (output.writes.length === 0) return;
  post(output);
  output = { type: "output", writes: [], omitted: 0 };
}

function programOutput(stream: "stdout" | "stderr", text: string, omitted: number) {
  const last = output.writes.at(-1);
  if (last?.[0] === stream) last[1] += text;
  else output.writes.push([stream, text]);
  output.omitted = omitted;
  outputTimer ??= setTimeout(sendOutput, 50);
}

type Ghc = {
  load(modules: { name: string; source: string }[], flags?: string[]): Promise<unknown>;
  run(stdin: string, args: string[], env: [string, string][]): Promise<unknown>;
  ghci(input: string, stdin: string, args: string[], env: [string, string][]): Promise<unknown>;
  reset(): Promise<void>;
  header(source: string): Promise<unknown>;
  highlight(source: string): Promise<unknown>;
  flagStates(offered: string[], selected: string[]): Promise<unknown>;
  flags(): Promise<string[]>;
  interrupt(): Promise<void>;
};

// The layers download and unpack at once. Progress counts the ones that
// aren't cached, if the server gave all their sizes.
async function boot(rootfsUrls: string[], runtimeUrl: string, keep: string[]): Promise<Ghc> {
  const [shim, dyld, fetched] = await Promise.all([
    import(/* @vite-ignore */ new URL("browser_wasi_shim.mjs", runtimeUrl).href),
    import(/* @vite-ignore */ new URL("dyld.mjs", runtimeUrl).href),
    Promise.all(rootfsUrls.map((url) => fetchLayer(url, keep))),
  ]);
  const downloads = fetched.filter((l) => l.total !== null);
  const total = downloads.every((l) => l.total! > 0) ? downloads.reduce((n, l) => n + l.total!, 0) : 0;
  if (downloads.length === 0) post({ type: "progress", phase: "cache" });
  let loaded = 0;
  const layers = await Promise.all(
    fetched.map(({ body, total: size }) =>
      extractTarGz(body, shim, (n: number) => {
        if (size === null || total === 0) return;
        loaded += n;
        post({ type: "progress", phase: "download", loaded, total });
      }),
    ),
  );
  const { rootfs, hsLibDir } = mergeLayers(shim, layers);
  post({ type: "progress", phase: "link" });
  return bootGhc({
    shim,
    dyld,
    rootfs,
    hsLibDir,
    onOutput: (stream: string, line: string) => console.debug(`[ghc ${stream}] ${line}`),
    onProgramOutput: programOutput,
  });
}

let ghc: Promise<Ghc> | null = null;
// Requests run one at a time: there is one GHC session.
let queue: Promise<unknown> = Promise.resolve();
// The run or GHCi line in progress, which an interrupt can stop, and
// whether one has.
let evaluating: number | null = null;
let interrupted = false;

// GHC's answers are as the driver gives them (Playground.hs).
const calls: { [T in Exclude<Call, "boot">]: (g: Ghc, r: Calls[T]["args"]) => Promise<unknown> } = {
  load: (g, r) => g.load(r.modules, r.flags),
  run: (g, r) => g.run(r.inputs.stdin, r.inputs.args, r.inputs.env),
  ghci: (g, r) => g.ghci(r.input, r.inputs.stdin, r.inputs.args, r.inputs.env),
  reset: (g) => g.reset(),
  header: (g, r) => g.header(r.source),
  highlight: (g, r) => g.highlight(r.source),
  flagStates: (g, r) => g.flagStates(r.offered, r.selected),
};

async function handle(request: Request): Promise<unknown> {
  if (request.type === "boot") {
    ghc = boot(request.rootfsUrls, request.runtimeUrl, request.keep);
    return { flags: await (await ghc).flags() };
  }
  if (!ghc) throw new Error("GHC hasn't been booted");
  const g = await ghc;
  const call = calls[request.type] as (g: Ghc, r: Request) => Promise<unknown>;
  if (request.type !== "run" && request.type !== "ghci") return call(g, request);
  evaluating = request.id;
  try {
    return await call(g, request);
  } finally {
    evaluating = null;
  }
}

self.onmessage = (event: MessageEvent<ToWorker>) => {
  const request = event.data;
  // The run or GHCi line that it interrupts is in progress, so it can't
  // wait its turn. GHC hands control back to JavaScript as it computes,
  // which is what lets this message arrive. One that comes too late, once
  // its target has finished, does nothing.
  if (request.type === "interrupt") {
    if (request.target !== evaluating) return;
    interrupted = true;
    ghc?.then((g) => g.interrupt()).catch(() => {});
    return;
  }
  queue = queue.then(async () => {
    const start = performance.now();
    interrupted = false;
    let response: Response;
    try {
      const result = await handle(request);
      response = { type: "response", id: request.id, ok: true, result, ms: performance.now() - start, interrupted };
    } catch (e) {
      response = { type: "response", id: request.id, ok: false, error: String(e), ms: performance.now() - start, interrupted };
    }
    // The output comes before the response that ends it.
    sendOutput();
    post(response);
  });
};
