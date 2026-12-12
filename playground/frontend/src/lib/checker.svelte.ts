// Live compilation: the modules are checked shortly after every edit. Edits
// made while a check is in progress start another one when it finishes.
//
// spec/Playground.tla models it: schedule is ScheduleCheck, the timer
// firing TimerFires, and the end of a load CheckDone.

import type { Compiler, LoadResult, Module } from "./compiler";
import type { CompileStatus } from "./types";

// How long after an edit the modules are checked, in milliseconds.
const pause = 300;

export class Checker {
  // The last load's result: what GHC has. null until the first, and again
  // after a switch of compilers, as nothing is loaded in the new one.
  result = $state<LoadResult | null>(null);
  // Whether a check is due or in progress.
  checking = $state(true);
  // Counts the edits (and every other cause of a check), for the notebook:
  // one during a cell interrupts it.
  edits = $state(0);
  status = $derived<CompileStatus>(
    this.checking || !this.result ? "checking"
    : this.result.stopped ? "stopped"
    : this.result.ok ? "ok"
    : "failed",
  );
  // What each file held when it was checked: the spans of the result's
  // identifiers are in that text.
  checkedSources = $derived<Record<string, string>>(
    Object.fromEntries((this.result?.modules ?? []).map((m) => [m.name, m.source])),
  );

  private timer: ReturnType<typeof setTimeout> | undefined;
  private inFlight = false;
  private again = false;
  // Waiting for the check in progress, and those after it, to finish.
  private whenChecked: (() => void)[] = [];

  // sync: brings the file names in step with the headers. files: the
  // modules to load, and the flags, as they are now.
  constructor(
    private compiler: Compiler,
    private sync: () => Promise<void>,
    private files: () => { modules: Module[]; flags: string[] },
  ) {
    this.check();
  }

  // Resolves once no check is due or in progress.
  checked(): Promise<void> {
    return this.checking ? new Promise((resolve) => this.whenChecked.push(resolve)) : Promise.resolve();
  }

  // Checks the modules shortly.
  schedule() {
    this.edits++;
    this.checking = true;
    clearTimeout(this.timer);
    this.timer = setTimeout(() => this.check(), pause);
  }

  // Checks the modules now, as when the flags change.
  now() {
    clearTimeout(this.timer);
    this.checking = true;
    this.check();
  }

  // After a switch of compilers: nothing is shown as compiled until the new
  // one has checked the modules.
  forget() {
    this.result = null;
  }

  private async check() {
    if (this.inFlight) {
      this.again = true;
      return;
    }
    this.inFlight = true;
    const editedAt = this.edits;
    await this.sync();
    const { modules, flags } = this.files();
    const loaded = await this.compiler.load(modules, flags);
    this.inFlight = false;
    // Shown even if another check is owed: it is what GHC has. A load that
    // a switch of compilers ended has no result.
    if (loaded) this.result = loaded;
    if (this.again) {
      this.again = false;
      this.check();
      return;
    }
    this.checking = this.edits !== editedAt;
    if (!this.checking) for (const resolve of this.whenChecked.splice(0)) resolve();
  }
}
