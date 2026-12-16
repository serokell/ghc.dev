// The Compiler that talks to GHC in a Web Worker (frontend/src/wasm/worker.ts).
//
// Requests wait their turn here, and are sent one at a time, once GHC is up
// and has answered the one before. A run or a GHCi line in progress can be
// interrupted: the driver throws UserInterrupt to it. GHC's own work (a load
// whose type checking doesn't finish) can't, so stopping it stops the
// worker; a new one boots from the cached bundle, and the last good load is
// repeated, before the requests that wait, so that runs and the notebook
// carry on.
//
// The compilers on offer are listed with their bundles. Switching to another
// stops the worker too, and the new one boots that compiler's bundle.
//
// spec/Playground.tla models this, with the page's requests: Abort, Stop,
// Switch, Boot, ClientStart and Deliver are the methods and steps below.

import { SvelteSet } from "svelte/reactivity";
import { type Compiler, type CompilerInfo, type Evaluation, type GhciOutput, type GhciResult, type Inputs, type ModuleHeader, type Highlights, type FlagStates, type LoadOutput, type LoadResult, type Module, type RunOutput, type RunResult } from "./compiler";
import { rootfsCache, type Call, type Calls, type Output, type Progress, type Request, type Response, type ToClient, type ToWorker } from "../wasm/protocol";

// How a request ends without an answer: aborted while it waited, or GHC
// was stopped or switched.
type Ended = "abort" | "stop" | "switch";

// A request waiting its turn, or in progress.
interface Job {
  id: number;
  request: Request;
  onOutput: ((output: Output) => void) | null;
  settle: (answer: Response | Ended) => void;
}

// A compiler's entry in the list of bundles (nix/combine-bundles.sh).
interface Bundle extends CompilerInfo {
  // The JS runtime, relative to the list.
  wasm: string;
}

const failed = (messages: string): LoadOutput => ({
  ok: false,
  messages,
  diagnostics: [],
  dumps: {},
  hasMain: false,
  idents: {},
  completions: null,
});

export class WorkerCompiler implements Compiler {
  compilers = $state<Bundle[]>([]);
  current = $state<Bundle | null>(null);
  downloaded = new SvelteSet<string>();
  missing = $state<string | null>(null);
  // What booting is doing, for the status bar; null once GHC is ready.
  progress = $state<string | null>("Downloading GHC…");
  booting = $state(true);
  bootFraction = $state<number | null>(0);
  session = $state(0);
  busy = $state<Compiler["busy"]>(null);

  private worker: Worker | null = null;
  private pending = new Map<number, (response: Response) => void>();
  private nextId = 0;
  private queue: Job[] = [];
  private active: Job | null = null;
  // Whether GHC is up, with the last good load again after a stop; or why
  // it couldn't start.
  private ready = false;
  private failure: string | null = null;
  private listed: Promise<void>;
  // GHC's flags, from its boot, for the completions of each load.
  private flags: string[] = [];
  // The last successful load, which a stopped load leaves GHC with again.
  private lastLoad: { modules: Module[]; flags: string[]; result: LoadResult } | null = null;

  // base: where the list of bundles and the bundles are. wanted: the id of the
  // compiler to start with; the first on offer if null, or not on offer.
  constructor(private base: URL, wanted: string | null) {
    // The site names the list by its hash, as it does every bundle, so a
    // browser can keep them. Unhashed, on the dev server, it comes from the
    // network every time: an old copy would boot an old GHC, and files from
    // the Nix store are all dated 1970, which a browser takes to mean it may
    // keep them for years, and which revalidation can't tell apart.
    const list = document.querySelector<HTMLMetaElement>('meta[name="ghc-bundles"]')?.content ?? "bundles.json";
    const cache = list === "bundles.json" ? "reload" : "default";
    this.listed = fetch(new URL(list, base), { cache }).then(async (r) => {
      if (!r.ok) throw new Error(`no GHC bundles at ${r.url} (HTTP ${r.status})`);
      const bundles: Bundle[] = await r.json();
      this.compilers = bundles;
      this.current = bundles.find((b) => b.id === wanted) ?? bundles[0];
      if (wanted !== null && this.current.id !== wanted) this.missing = wanted;
      this.refreshDownloaded();
    });
    this.spawn(null);
  }

  private url(path: string): string {
    return new URL(path, this.base).href;
  }

  // Which rootfs layers are in the cache.
  private async refreshDownloaded() {
    let urls: string[] = [];
    try {
      const cache = await caches.open(rootfsCache);
      urls = (await cache.keys()).map((k) => k.url);
    } catch {
      // No Cache API, e.g. in a private window: nothing is kept.
    }
    this.downloaded.clear();
    for (const b of this.compilers) {
      for (const l of b.rootfs) if (urls.includes(this.url(l.file))) this.downloaded.add(l.file);
    }
  }

  // A new worker, which boots the current compiler and loads `reload`
  // (Boot), and then takes the requests that wait.
  private spawn(reload: { modules: Module[]; flags: string[] } | null) {
    const worker = new Worker(new URL("../wasm/worker.ts", import.meta.url), { type: "module" });
    this.worker = worker;
    this.ready = false;
    worker.onmessage = (event: MessageEvent<ToClient>) => {
      const message = event.data;
      if (message.type === "output") {
        this.active?.onOutput?.(message);
        return;
      }
      if (message.type === "cached") {
        this.refreshDownloaded();
        return;
      }
      if (message.type === "progress") {
        this.progress = describe(message, this.current?.release ?? "");
        this.bootFraction = message.phase === "download" ? message.loaded / message.total : null;
        return;
      }
      const pending = this.pending.get(message.id);
      this.pending.delete(message.id);
      pending?.(message);
    };
    const boot = async () => {
      await this.listed;
      const bundle = this.current!;
      const booted = await this.send({
        type: "boot",
        id: this.nextId++,
        rootfsUrls: bundle.rootfs.map((l) => this.url(l.file)),
        runtimeUrl: this.url(bundle.wasm),
        keep: this.compilers.flatMap((b) => b.rootfs.map((l) => this.url(l.file))),
      });
      if (!booted.ok) throw new Error(booted.error);
      if (this.worker === worker) this.flags = (booted.result as Calls["boot"]["result"]).flags;
      if (reload) {
        const loaded = await this.send({ type: "load", id: this.nextId++, ...reload });
        if (this.worker === worker && loaded.ok && (loaded.result as LoadOutput).ok) this.session++;
      }
    };
    boot().then(
      () => {
        if (this.worker !== worker) return;
        this.progress = null;
        this.booting = false;
        this.ready = true;
        this.pump();
      },
      (e) => {
        if (this.worker !== worker) return;
        this.progress = `Couldn't start GHC: ${e.message}`;
        this.booting = false;
        this.failure = String(e);
        this.pump();
      },
    );
  }

  // Stops the worker and starts another (Respawn). The request in progress
  // ends unanswered; on a switch, so do those waiting, which were for the
  // other compiler.
  private respawn(why: "stop" | "switch", progress: string) {
    this.worker?.terminate();
    this.pending.clear();
    const ended = this.active ? [this.active] : [];
    if (why === "switch") ended.push(...this.queue.splice(0));
    this.active = null;
    this.busy = null;
    this.failure = null;
    this.progress = progress;
    this.booting = true;
    this.bootFraction = null;
    this.spawn(why === "stop" ? this.lastLoad : null);
    for (const job of ended) job.settle(why);
  }

  stop() {
    if (this.busy !== "load" && this.busy !== "reset") return;
    this.respawn("stop", "Restarting GHC…");
  }

  select(id: string) {
    const bundle = this.compilers.find((b) => b.id === id);
    if (!bundle || bundle === this.current) return;
    this.current = bundle;
    this.missing = null;
    this.lastLoad = null;
    this.respawn("switch", `Starting GHC ${bundle.release}…`);
  }

  async clearDownloads() {
    try {
      await caches.delete(rootfsCache);
    } catch {
      // No Cache API: nothing to clear.
    }
    await this.refreshDownloaded();
  }

  // Sends a request to the current worker, without queueing.
  private send(request: Request): Promise<Response> {
    return new Promise((resolve) => {
      this.pending.set(request.id, resolve);
      this.worker!.postMessage(request satisfies ToWorker);
    });
  }

  // Starts the next request, once GHC is up and has answered the one before
  // (ClientStart). If GHC couldn't start, they all fail.
  private pump() {
    if (this.failure !== null) {
      for (const job of this.queue.splice(0)) {
        job.settle({ type: "response", id: job.id, ok: false, error: this.failure, ms: 0, interrupted: false });
      }
      return;
    }
    if (!this.ready || this.active) return;
    const job = this.queue.shift();
    if (!job) return;
    this.active = job;
    this.busy = job.request.type as Exclude<Call, "boot">;
    this.send(job.request).then((response) => {
      if (this.active !== job) return;
      this.active = null;
      this.busy = null;
      job.settle(response);
      this.pump();
    });
  }

  // Queues a request. Aborting `signal` drops it if it is still waiting
  // (it ends unanswered), and interrupts it if it is in progress (Abort).
  private request<T extends Exclude<Call, "boot">>(
    type: T,
    args: Calls[T]["args"],
    { onOutput = null, signal }: { onOutput?: ((output: Output) => void) | null; signal?: AbortSignal } = {},
  ): Promise<Response | Ended> {
    if (signal?.aborted) return Promise.resolve("abort");
    return new Promise((settle) => {
      const id = this.nextId++;
      const job: Job = { id, request: { ...args, type, id } as Request, onOutput, settle };
      signal?.addEventListener(
        "abort",
        () => {
          const i = this.queue.indexOf(job);
          if (i >= 0) {
            this.queue.splice(i, 1);
            settle("abort");
          } else if (this.active === job) {
            this.worker!.postMessage({ type: "interrupt", target: id } satisfies ToWorker);
          }
        },
        { once: true },
      );
      this.queue.push(job);
      this.pump();
    });
  }

  // A good load is GHC's new session (Deliver).
  async load(modules: Module[], flags: string[] = []): Promise<LoadResult | null> {
    const answer = await this.request("load", { modules, flags });
    if (answer === "stop") {
      const last = this.lastLoad;
      // Its diagnostics are of other text.
      if (last) return { ...last.result, messages: "Stopped. GHC was restarted with the last modules that compiled.\n", diagnostics: [], stopped: true, ms: null };
      return { ...failed("Stopped. GHC was restarted.\n"), modules, stopped: false, ms: null };
    }
    if (typeof answer === "string") return null;
    if (!answer.ok) return { ...failed(answer.error), modules, stopped: false, ms: answer.ms };
    const output = answer.result as Calls["load"]["result"];
    const completions = output.completions && { ...output.completions, flags: this.flags };
    const result: LoadResult = { ...output, completions, modules, stopped: false, ms: answer.ms };
    if (result.ok) {
      this.lastLoad = { modules, flags, result };
      this.session++;
    }
    return result;
  }

  async run(inputs: Inputs, { onOutput, signal }: Evaluation<RunOutput> = {}): Promise<RunResult | null> {
    const sofar: RunOutput = { stdout: "", stderr: "", omitted: 0 };
    const stream = (o: Output) => {
      for (const [s, text] of o.writes) sofar[s] += text;
      sofar.omitted = o.omitted;
      onOutput?.({ ...sofar });
    };
    const answer = await this.request("run", { inputs }, { onOutput: stream, signal });
    if (typeof answer === "string") return null;
    if (!answer.ok) return { stdout: "", stderr: answer.error, omitted: 0, exitCode: -1, ms: answer.ms };
    return { ...(answer.result as Calls["run"]["result"]), ms: answer.ms };
  }

  async ghci(input: string, inputs: Inputs, { onOutput, signal }: Evaluation<GhciOutput> = {}): Promise<GhciResult | null> {
    const sofar: GhciOutput = { output: "", omitted: 0 };
    const stream = (o: Output) => {
      for (const [, text] of o.writes) sofar.output += text;
      sofar.omitted = o.omitted;
      onOutput?.({ ...sofar });
    };
    const answer = await this.request("ghci", { input, inputs }, { onOutput: stream, signal });
    if (typeof answer === "string") return null;
    if (!answer.ok) return { output: `${answer.error}\n`, omitted: 0, interrupted: answer.interrupted, names: null };
    return { ...(answer.result as Calls["ghci"]["result"]), interrupted: answer.interrupted };
  }

  async reset(): Promise<void> {
    await this.request("reset", {});
  }

  // A request whose answer is { ok: false } if it has none.
  private async parse<T extends "header" | "highlight" | "flagStates">(type: T, args: Calls[T]["args"]): Promise<Calls[T]["result"] | { ok: false }> {
    const answer = await this.request(type, args);
    return typeof answer !== "string" && answer.ok ? (answer.result as Calls[T]["result"]) : { ok: false };
  }

  highlight(source: string): Promise<Highlights> {
    return this.parse("highlight", { source });
  }

  flagStates(offered: string[], selected: string[]): Promise<FlagStates> {
    return this.parse("flagStates", { offered, selected });
  }

  header(source: string): Promise<ModuleHeader> {
    return this.parse("header", { source });
  }
}

function describe(progress: Progress, version: string): string {
  switch (progress.phase) {
    case "download": {
      const mb = (n: number) => (n / 1e6).toFixed(0);
      return `Downloading GHC ${version}: ${mb(progress.loaded)} of ${mb(progress.total)} MB`;
    }
    case "cache":
      return `Loading GHC ${version}…`;
    case "link":
      return `Starting GHC ${version}…`;
  }
}
