<script lang="ts">
  // The Dumps tab's Flags page: which dumps every load makes, what they
  // suppress, and -dno-typeable-binds. A change waits for Generate, which
  // compiles again with it.
  //
  // A flag can turn others on (-dsuppress-all, -ddump-tc-trace) or off: GHC
  // says which, as it parses the flags picked, after every change. Such a
  // flag shows as GHC has it, and can't be changed while it is so; what was
  // picked for it is kept, and comes back when nothing forces it.
  import type { FlagStates } from "./compiler";
  import { defaultFlags, dumpFlagGroups, normalizeFlags, otherFlags, suppressFlags } from "./ghc-flags";

  interface Props {
    // The flags in use, and the ones picked here.
    applied: string[];
    draft: string[];
    onapply: (flags: string[]) => void;
    // Which flags the picked ones turn on or off, as GHC parses them.
    flagStates: (selected: string[]) => Promise<FlagStates>;
  }

  let { applied, draft = $bindable(), onapply, flagStates }: Props = $props();

  // Forced on or off: by which flag. Only the answer to the latest question
  // counts.
  let forced = $state<{ on: Record<string, string>; off: Record<string, string | null> }>({ on: {}, off: {} });
  let asked = 0;
  $effect(() => {
    const selected = [...draft];
    const question = ++asked;
    flagStates(selected).then((r) => {
      if (question === asked && r.ok) forced = { on: r.on, off: r.off };
    });
  });

  // The full flag, and why it is forced, if it is.
  function why(flag: string): string {
    if (flag in forced.on) return `${flag}\nOn: ${forced.on[flag]} implies it`;
    if (flag in forced.off) return `${flag}\nOff: ${forced.off[flag] ?? "another flag"} turns it off`;
    return flag;
  }

  // A chip's name: the flag without -d, and without what its group says
  // (tc-trace, uniques, no-typeable-binds).
  const short = (flag: string) => flag.replace(/^-d(dump-|suppress-)?/, "");

  const groups = [
    ...dumpFlagGroups,
    { title: "Suppress", flags: suppressFlags },
    { title: "Typeable", flags: otherFlags },
  ];

  function toggle(flag: string, on: boolean) {
    draft = normalizeFlags(on ? [...draft, flag] : draft.filter((f) => f !== flag));
  }

  const same = (a: readonly string[], b: readonly string[]) => a.length === b.length && a.every((f, i) => f === b[i]);
  const defaults = normalizeFlags(defaultFlags);
</script>

<div class="page">
  <div class="flags">
    {#each groups as group, i (group.title)}
      <div class="group" role="group" aria-labelledby="flag-group-{i}">
        <span class="title" id="flag-group-{i}"><span class="line"><span class="name">{group.title}</span></span></span>
        <div class="chips">
          {#each group.flags as flag (flag)}
            {@const isForced = flag in forced.on || flag in forced.off}
            {@const pressed = flag in forced.on || (!(flag in forced.off) && draft.includes(flag))}
            <!-- aria-disabled, not disabled: a forced chip still shows why. -->
            <button
              class="chip"
              class:forced={isForced}
              aria-pressed={pressed}
              aria-disabled={isForced}
              title={why(flag)}
              onclick={() => isForced || toggle(flag, !pressed)}
            >
              {#if isForced}
                <svg width="9" height="10" viewBox="0 0 9 10" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.2"><rect x="1" y="4.4" width="7" height="5" rx="1" /><path d="M2.6 4.4V3a1.9 1.9 0 0 1 3.8 0v1.4" /></svg>
              {/if}
              <span class="name">{short(flag)}</span>
            </button>
          {/each}
        </div>
      </div>
    {/each}
  </div>

  <div class="actions">
    <!-- Only for flags not in use: those in use made the dumps there are. -->
    <button class="generate" disabled={same(draft, applied)} onclick={() => onapply(draft)}>
      <svg width="12" height="12" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M13.2 6.4A5.4 5.4 0 0 0 3.4 5M2.8 9.6a5.4 5.4 0 0 0 9.8 1.4" /><path d="M13.4 2.6v3.8H9.6M2.6 13.4V9.6h3.8" /></svg>
      Generate
    </button>
    <button class="defaults" disabled={same(draft, defaults)} onclick={() => (draft = [...defaults])}>Defaults</button>
  </div>
</div>

<style>
  /* The flags scroll; the buttons stay at the foot. */
  .page {
    flex: 1;
    min-height: 0;
    display: flex;
    flex-direction: column;
  }
  /* A row for each group: its name in a column of names, and its chips,
     which wrap. */
  .flags {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 14px 16px;
    display: grid;
    grid-template-columns: max-content 1fr;
    align-content: start;
  }
  /* Rules between the groups, and between the names and the chips, as
     between a table's cells: the cells have the room around them, so that
     the rules meet. */
  .group {
    grid-column: 1 / -1;
    display: grid;
    grid-template-columns: subgrid;
  }
  .group + .group {
    border-top: 1px solid var(--border);
  }
  .group > * {
    padding-top: 9px;
    padding-bottom: 9px;
  }
  .group:first-child > * {
    padding-top: 0;
  }
  .group:last-child > * {
    padding-bottom: 0;
  }
  /* At the column's right, against the rule, and centred on the first row
     of chips. */
  .title {
    padding-right: 16px;
    border-right: 1px solid var(--border);
    display: flex;
    justify-content: flex-end;
    font-size: 11px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--text-dim);
  }
  .title .line {
    height: 26px;
    display: flex;
    align-items: center;
  }
  .chips {
    padding-left: 16px;
    display: flex;
    flex-wrap: wrap;
    gap: 6px;
  }
  /* Outlined when off, filled when on. */
  .chip {
    height: 26px;
    padding: 0 10px;
    display: inline-flex;
    align-items: center;
    gap: 5px;
    border: 1px solid var(--border-strong);
    border-radius: 13px;
    background: transparent;
    color: var(--text);
    font-family: var(--font-mono);
    font-size: 12px;
    cursor: pointer;
  }
  .chip:hover:not(.forced) {
    color: var(--text-bright);
    background: var(--tab-hover);
  }
  .chip[aria-pressed="true"] {
    border-color: var(--accent);
    background: color-mix(in srgb, var(--accent) 22%, transparent);
    color: var(--text-bright);
  }
  .chip[aria-pressed="true"]:hover:not(.forced) {
    background: color-mix(in srgb, var(--accent) 30%, transparent);
  }
  /* As GHC has it, not to be changed while another flag forces it: dashed,
     with a lock. */
  .chip.forced {
    border-style: dashed;
    color: var(--text-dim);
    cursor: default;
  }
  .chip.forced[aria-pressed="true"] {
    background: color-mix(in srgb, var(--accent) 10%, transparent);
  }
  .chip:focus-visible {
    outline-offset: 2px;
  }
  /* Centred by its capitals and baseline, as the eye centres it, where the
     browser can trim the text to them: a font's box has more room below
     the baseline (for descenders) than above the capitals. As the error
     hover's label. */
  @supports (text-box: trim-both cap alphabetic) {
    .chip .name,
    .title .name {
      text-box: trim-both cap alphabetic;
    }
  }
  .actions {
    padding: 10px 16px;
    display: flex;
    align-items: center;
    gap: 10px;
    background: var(--panel);
    border-top: 1px solid var(--border);
  }
  .actions button {
    height: 30px;
    padding: 0 14px;
    border-radius: 6px;
    font-size: 13px;
    cursor: pointer;
  }
  /* As the Run button. */
  .generate {
    border: none;
    background-color: var(--button);
    background-image: var(--button-light);
    color: var(--button-ink);
    font-weight: 600;
    display: inline-flex;
    align-items: center;
    gap: 7px;
  }
  .generate:hover:not(:disabled) {
    background-image: var(--button-light-hover);
  }
  .generate:disabled {
    opacity: 0.4;
    cursor: default;
  }
  .generate:focus-visible {
    outline-offset: 2px;
  }
  .defaults {
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
  }
  .defaults:hover:not(:disabled) {
    background: var(--tab-hover);
    color: var(--text-bright);
  }
  .defaults:disabled {
    color: var(--text-faint);
    cursor: default;
  }
</style>
