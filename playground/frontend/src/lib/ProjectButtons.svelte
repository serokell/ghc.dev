<script lang="ts">
  // The project's buttons: copy a link to it, save a JSON snapshot of it,
  // or load one. Each says what it does on hover, with the link's length
  // and the snapshot's size.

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

  // Measured each time the pointer comes over the buttons, as the project
  // may have changed.
  let measured = $state<{ link: number; snapshot: number } | null>(null);
  // Kilobytes as the compiler picker counts megabytes: by thousands.
  const kb = (bytes: number) => {
    const n = bytes / 1000;
    return `${n < 10 ? n.toFixed(1) : Math.round(n).toLocaleString("en")} KB`;
  };

  function measure() {
    if (ready) sizes().then((s) => (measured = s));
  }

  let fileInput: HTMLInputElement;

  function picked(event: Event) {
    const input = event.currentTarget as HTMLInputElement;
    const file = input.files?.[0];
    input.value = "";
    if (file) onload(file);
  }
</script>

<span class="buttons" role="group" aria-label="Project" onpointerenter={measure} onfocusin={measure}>
  <button
    aria-label="Link"
    disabled={!ready}
    title={measured && ready ? `Copy a link to this project (${measured.link.toLocaleString("en")} chars)` : "Copy a link to this project"}
    onclick={onlink}
  >
    <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M6.6 9.4a2.6 2.6 0 0 0 3.7 0l2.3-2.3a2.6 2.6 0 0 0-3.7-3.7l-.9.9M9.4 6.6a2.6 2.6 0 0 0-3.7 0L3.4 8.9a2.6 2.6 0 0 0 3.7 3.7l.9-.9" /></svg>
    <span class="button-label">Link</span>
  </button>
  <button
    aria-label="Save"
    disabled={!ready}
    title={measured && ready ? `Download a JSON snapshot (${kb(measured.snapshot)})` : "Download a JSON snapshot"}
    onclick={onsave}
  >
    <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M8 2.5v8M4.8 7.6 8 10.8l3.2-3.2M2.8 13.2h10.4" /></svg>
    <span class="button-label">Save</span>
  </button>
  <button aria-label="Load" title="Open a JSON snapshot" onclick={() => fileInput.click()}>
    <svg width="13" height="13" viewBox="0 0 16 16" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round"><path d="M8 10.8v-8M4.8 5.7 8 2.5l3.2 3.2M2.8 13.2h10.4" /></svg>
    <span class="button-label">Load</span>
  </button>
  <input bind:this={fileInput} type="file" accept=".json,application/json" hidden onchange={picked} />
</span>

<style>
  /* As the layout switch: the compiler picker's button, in three. */
  .buttons {
    height: 30px;
    display: inline-flex;
    border: 1px solid rgba(255, 255, 255, 0.18);
    border-radius: 6px;
    background: rgba(255, 255, 255, 0.06);
    overflow: hidden;
  }
  button {
    padding: 0 12px;
    display: inline-flex;
    align-items: center;
    gap: 7px;
    border: none;
    background: transparent;
    color: var(--text-bright);
    font-size: 13px;
    cursor: pointer;
  }
  button + button {
    border-left: 1px solid rgba(255, 255, 255, 0.18);
  }
  button:hover:not(:disabled) {
    background: rgba(255, 255, 255, 0.12);
  }
  button:disabled {
    color: var(--text-dim);
    cursor: default;
  }
  /* Only the icons, where the header would be cut off (App.svelte). */
  @media (max-width: 1050px) {
    button {
      padding: 0 10px;
    }
    .button-label {
      display: none;
    }
  }
</style>
