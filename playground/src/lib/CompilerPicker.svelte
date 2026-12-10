<script lang="ts">
  import { tick } from "svelte";
  import { shortVersion, type CompilerInfo } from "./compiler";

  interface Props {
    compilers: CompilerInfo[];
    current: CompilerInfo;
    // The ids of the compilers the browser has downloaded.
    downloaded: ReadonlySet<string>;
    onselect: (id: string) => void;
    onclear: () => void;
  }

  let { compilers, current, downloaded, onselect, onclear }: Props = $props();

  let open = $state(false);
  let wrap = $state<HTMLElement>();
  let menu = $state<HTMLElement>();

  const mb = (bytes: number) => Math.round(bytes / 1e6);
  let downloadedMb = $derived(mb(compilers.filter((c) => downloaded.has(c.id)).reduce((n, c) => n + c.size, 0)));

  async function toggle() {
    open = !open;
    if (open) {
      await tick();
      menu?.querySelector<HTMLElement>('[aria-checked="true"]')?.focus();
    }
  }

  function pick(id: string) {
    open = false;
    onselect(id);
  }

  // Up and down move between the menu's items; Escape closes it.
  function keydown(event: KeyboardEvent) {
    if (!open) return;
    if (event.key === "Escape") {
      open = false;
      wrap?.querySelector<HTMLElement>(".picker")?.focus();
    } else if (event.key === "ArrowDown" || event.key === "ArrowUp") {
      event.preventDefault();
      const items = [...(menu?.querySelectorAll<HTMLElement>("[role^=menuitem]:not(:disabled)") ?? [])];
      const at = items.indexOf(document.activeElement as HTMLElement);
      const step = event.key === "ArrowDown" ? 1 : -1;
      items[(at + step + items.length) % items.length]?.focus();
    }
  }

  function outside(event: MouseEvent) {
    if (open && !wrap?.contains(event.target as Node)) open = false;
  }
</script>

<svelte:window onclick={outside} onkeydown={keydown} />

{#snippet label(c: CompilerInfo)}
  <!-- Each part a label of its own, as the button sets them apart. -->
  <span class="button-label">GHC {shortVersion(c.ghcVersion)}</span>{#if c.indexState !== null}{" "}<span
      class="button-label with">+ packages</span>{/if}
{/snippet}

<span class="picker-wrap" bind:this={wrap}>
  <button class="picker" aria-haspopup="menu" aria-expanded={open} onclick={toggle}>
    {@render label(current)}
    <svg class="caret" width="10" height="10" viewBox="0 0 10 10" aria-hidden="true">
      <path d="M2 3.5l3 3 3-3" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  </button>
  {#if open}
    <div class="menu" role="menu" aria-label="Compiler" bind:this={menu}>
      {#each compilers as c, i (c.id)}
        {#if i > 0 && c.ghcVersion !== compilers[i - 1].ghcVersion}
          <div class="divider" role="separator"></div>
        {/if}
        <button class="option" role="menuitemradio" aria-checked={c.id === current.id} onclick={() => pick(c.id)}>
          <span class="check" aria-hidden="true">✓</span>
          <span>{@render label(c)}</span>
          <span class="badge">
            {#if downloaded.has(c.id)}
              <span class="saved" title="Already downloaded: opens without a download">Downloaded</span>
            {/if}
          </span>
          <span class="size">{mb(c.size)} MB</span>
        </button>
      {/each}
      <div class="divider" role="separator"></div>
      <button class="clear" role="menuitem" disabled={downloaded.size === 0} onclick={onclear}>
        {#if downloaded.size > 0}
          Clear downloads <span class="size">{downloadedMb} MB</span>
        {:else}
          No downloads to clear
        {/if}
      </button>
    </div>
  {/if}
</span>

<style>
  .picker-wrap {
    position: relative;
  }
  /* As the project menu's button. */
  .picker {
    height: 30px;
    padding: 0 12px;
    display: inline-flex;
    align-items: center;
    gap: 8px;
    border: 1px solid rgba(255, 255, 255, 0.18);
    border-radius: 6px;
    background: rgba(255, 255, 255, 0.06);
    color: var(--text-bright);
    font-size: 13px;
    cursor: pointer;
  }
  .picker:hover,
  .picker[aria-expanded="true"] {
    background: rgba(255, 255, 255, 0.12);
  }
  .caret {
    opacity: 0.7;
  }
  .with {
    color: var(--text-dim);
  }

  .menu {
    position: absolute;
    z-index: 10;
    right: 0;
    top: calc(100% + 6px);
    min-width: 220px;
    max-width: calc(100vw - 32px);
    box-sizing: border-box;
    padding: 6px;
    background: #26262b;
    border: 1px solid var(--border-strong);
    border-radius: 8px;
    box-shadow: 0 12px 32px rgba(0, 0, 0, 0.5);
    /* The check, the name, the badge and the size, shared by every row
       (subgrid), so that the badges and the sizes line up. A row's left
       padding falls in the first column, hence its 10px over the check's
       18px. */
    display: grid;
    grid-template-columns: 28px 1fr auto auto;
    column-gap: 8px;
  }
  .menu > * {
    grid-column: 1 / -1;
  }
  .divider {
    height: 1px;
    margin: 4px 6px;
    background: var(--border);
  }
  .option,
  .clear {
    width: 100%;
    padding: 8px 10px;
    border: none;
    border-radius: 5px;
    background: transparent;
    color: var(--text);
    font-size: 13px;
    text-align: left;
    white-space: nowrap;
    cursor: pointer;
  }
  .option {
    display: grid;
    grid-template-columns: subgrid;
    align-items: baseline;
  }
  .option:hover,
  .option:focus-visible {
    background: var(--tab-hover);
    color: var(--text-bright);
  }
  .option[aria-checked="true"] {
    background: rgba(171, 163, 207, 0.12);
    color: var(--text-bright);
  }
  .check {
    color: var(--accent);
    visibility: hidden;
  }
  .option[aria-checked="true"] .check {
    visibility: visible;
  }
  .size {
    padding-left: 8px;
    font-size: 12px;
    color: var(--text-dim);
    text-align: right;
    font-variant-numeric: tabular-nums;
  }
  /* The text lines up on its baseline, but a pill looks aligned when it is
     centred. */
  .badge {
    align-self: center;
    display: flex;
  }
  .saved {
    margin-left: 16px;
    padding: 1px 6px;
    border-radius: 999px;
    font-size: 11px;
    color: var(--success);
    background: rgba(143, 203, 155, 0.12);
  }
  .clear {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    gap: 24px;
    padding-left: 36px;
  }
  .clear:hover:not(:disabled) {
    background: var(--tab-hover);
    color: var(--error);
  }
  .clear:disabled {
    color: var(--text-faint);
    cursor: default;
  }
</style>
