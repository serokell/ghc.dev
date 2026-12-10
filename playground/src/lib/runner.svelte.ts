// Running the program, when the visitor asks. The last run's output is
// shown as long as it is of the program as it is, with the inputs as they
// are (whenever the key is the run's again, as when an edit is undone).
//
// spec/Playground.tla models it: run is RunClick, and its continuations
// RunCont and RunDone; interrupt is RunInterrupt.

import type { Compiler, Inputs, RunOutput, RunResult } from "./compiler";
import type { Checker } from "./checker.svelte";

export class Runner {
  // Whether a run is waiting for the check, or in progress.
  running = $state(false);
  waiting = $state(false);
  // A run's output so far, as it streams in.
  output = $state<RunOutput | null>(null);
  last = $state<{ key: string; result: RunResult } | null>(null);
  // Whether the checked modules have a `main` to run.
  runnable = $derived.by(() => (this.checker.result?.ok ?? false) && this.checker.result!.hasMain);
  // What a run's output depends on: the files, as loaded (the modules and
  // the files the program reads); the compiler, whose libraries it runs
  // with; and the inputs.
  key = $derived.by(() =>
    this.checker.result?.ok ? JSON.stringify([this.compiler.current?.id, this.checker.checkedSources, this.inputs()]) : null,
  );
  // The last run's result, if it is of the program as it is.
  current = $derived(this.last !== null && this.last.key === this.key ? this.last.result : null);

  // Counts the runs, to tell whether one waiting was cancelled.
  private runs = 0;
  private controller: AbortController | null = null;

  constructor(
    private compiler: Compiler,
    private checker: Checker,
    private inputs: () => Inputs,
  ) {}

  // A run asked for during a check runs the modules as they are, once
  // checked: the key is taken as the run is sent, so that no other load
  // comes between.
  async run() {
    if (!this.runnable || this.running) return;
    const id = ++this.runs;
    this.running = true;
    this.output = null;
    if (this.checker.checking) {
      this.waiting = true;
      await this.checker.checked();
      if (id !== this.runs) return;
      this.waiting = false;
      if (!this.runnable) {
        this.running = false;
        return;
      }
    }
    const key = this.key!;
    const controller = (this.controller = new AbortController());
    const result = await this.compiler.run(this.inputs(), { onOutput: (o) => (this.output = o), signal: controller.signal });
    this.controller = null;
    // A run that never ran (aborted while it waited its turn, or GHC was
    // restarted) leaves no output.
    if (result) this.last = { key, result };
    this.output = null;
    this.running = false;
  }

  // Cancels the run while it waits for the check; interrupts it once sent.
  interrupt() {
    if (this.waiting) {
      this.runs++;
      this.waiting = false;
      this.running = false;
    } else this.controller?.abort();
  }
}
