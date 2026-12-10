<script lang="ts">
  // The project's menu: copy a link to it, save a JSON snapshot of it, or
  // load one. Built as the compiler picker is.
  import { tick } from "svelte";

  interface Props {
    // Whether there is a project to link to or save: once the compiler is
    // known.
    ready: boolean;
    // The link's length in characters, and the snapshot's size in bytes.
    sizes: () => Promise<{ link: number; snapshot: number }>;
    onlink: () => void;
    onsave: () => void;
    onload: (file: File) => void;
  }

  let { ready, sizes, onlink, onsave, onload }: Props = $props();

  // Measured each time the menu opens, as the project may have changed.
  let measured = $state<{ link: number; snapshot: number } | null>(null);
  // Kilobytes as the compiler picker counts megabytes: by thousands.
  const kb = (bytes: number) => {
    const n = bytes / 1000;
    return `${n < 10 ? n.toFixed(1) : Math.round(n).toLocaleString("en")} KB`;
  };

  let open = $state(false);
  let wrap = $state<HTMLElement>();
  let menu = $state<HTMLElement>();
  let fileInput: HTMLInputElement;

  async function toggle() {
    open = !open;
    if (open) {
      measured = null;
      if (ready) sizes().then((s) => (measured = s));
      await tick();
      menu?.querySelector<HTMLElement>("[role=menuitem]:not(:disabled)")?.focus();
    }
  }

  function choose(action: () => void) {
    open = false;
    action();
  }

  function picked(event: Event) {
    const input = event.currentTarget as HTMLInputElement;
    const file = input.files?.[0];
    input.value = "";
    if (file) onload(file);
  }

  // Up and down move between the menu's items; Escape closes it.
  function keydown(event: KeyboardEvent) {
    if (!open) return;
    if (event.key === "Escape") {
      open = false;
      wrap?.querySelector<HTMLElement>(".picker")?.focus();
    } else if (event.key === "ArrowDown" || event.key === "ArrowUp") {
      event.preventDefault();
      const items = [...(menu?.querySelectorAll<HTMLElement>("[role=menuitem]:not(:disabled)") ?? [])];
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

<span class="picker-wrap" bind:this={wrap}>
  <button class="picker" aria-haspopup="menu" aria-expanded={open} onclick={toggle}>
    <span class="button-label">Project</span>
    <svg class="caret" width="10" height="10" viewBox="0 0 10 10" aria-hidden="true">
      <path d="M2 3.5l3 3 3-3" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  </button>
  {#if open}
    <div class="menu" role="menu" aria-label="Project" bind:this={menu}>
      <button class="item" role="menuitem" disabled={!ready} onclick={() => choose(onlink)}>
        <span class="name"><svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M6.6 9.4a2.6 2.6 0 0 0 3.7 0l2.3-2.3a2.6 2.6 0 0 0-3.7-3.7l-.9.9M9.4 6.6a2.6 2.6 0 0 0-3.7 0L3.4 8.9a2.6 2.6 0 0 0 3.7 3.7l.9-.9" /></svg> Link</span> <span class="hint">Copy a link to this project</span>
        <span class="size">{measured && ready ? `${measured.link.toLocaleString("en")} chars` : ""}</span>
      </button>
      <button class="item" role="menuitem" disabled={!ready} onclick={() => choose(onsave)}>
        <span class="name"><svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M8 2.5v8M4.8 7.6 8 10.8l3.2-3.2M2.8 13.2h10.4" /></svg> Save</span> <span class="hint">Download a JSON snapshot</span>
        <span class="size">{measured && ready ? kb(measured.snapshot) : ""}</span>
      </button>
      <button class="item" role="menuitem" onclick={() => choose(() => fileInput.click())}>
        <span class="name"><svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M8 10.8v-8M4.8 5.7 8 2.5l3.2 3.2M2.8 13.2h10.4" /></svg> Load</span> <span class="hint">Open a JSON snapshot</span>
        <span class="size"></span>
      </button>
    </div>
  {/if}
  <input bind:this={fileInput} type="file" accept=".json,application/json" hidden onchange={picked} />
</span>

<style>
  .picker-wrap {
    position: relative;
  }
  /* As the compiler picker. */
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
    /* The name, the description and the size, shared by every row
       (subgrid), so that the descriptions and the sizes line up. */
    display: grid;
    grid-template-columns: auto auto auto;
    column-gap: 24px;
  }
  .item {
    grid-column: 1 / -1;
    display: grid;
    grid-template-columns: subgrid;
    width: 100%;
    padding: 8px 10px;
    border: none;
    border-radius: 5px;
    background: transparent;
    color: var(--text);
    font-size: 13px;
    text-align: left;
    white-space: nowrap;
    align-items: baseline;
    cursor: pointer;
  }
  .item:hover:not(:disabled),
  .item:focus-visible {
    background: var(--tab-hover);
    color: var(--text-bright);
  }
  .item:disabled {
    color: var(--text-faint);
    cursor: default;
  }
  .hint {
    font-size: 12px;
    color: var(--text-dim);
  }
  /* On the text's baseline, as the other columns are: the icon is centred
     on its own, so that it doesn't set the baseline. */
  .name {
    display: inline-flex;
    align-items: baseline;
    gap: 8px;
  }
  .name svg {
    align-self: center;
  }
  /* As wide before the sizes are measured as after ("100,000 chars"), so
     that the menu doesn't widen when they come. */
  .size {
    min-width: 13ch;
    font-size: 12px;
    color: var(--text-dim);
    text-align: right;
    font-variant-numeric: tabular-nums;
  }
  .item:disabled .hint {
    color: var(--text-faint);
  }
</style>
