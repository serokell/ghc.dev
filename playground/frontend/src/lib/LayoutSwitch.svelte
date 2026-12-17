<script lang="ts">
  // Which panels are shown: the editor, both, or the output, one click
  // each. As the project's buttons (ProjectButtons).
  import type { Layout } from "./storage";

  interface Props {
    layout: Layout;
  }

  let { layout = $bindable() }: Props = $props();

  // In the order of the panels, left to right. Each icon is the page, with
  // the panels shown filled.
  const layouts: { id: Layout; label: string; left: boolean; right: boolean }[] = [
    { id: "editor", label: "Editor only", left: true, right: false },
    { id: "both", label: "Editor and output", left: true, right: true },
    { id: "output", label: "Output only", left: false, right: true },
  ];
</script>

<span class="switch" role="group" aria-label="Layout">
  {#each layouts as l (l.id)}
    <button aria-label={l.label} title={l.label} aria-pressed={layout === l.id} onclick={() => (layout = l.id)}>
      <svg width="16" height="16" viewBox="0 0 16 16" aria-hidden="true">
        {#if l.left}<rect x="1.8" y="2.8" width="6.2" height="10.4" fill="currentColor" fill-opacity="0.45" />{/if}
        {#if l.right}<rect x="8" y="2.8" width="6.2" height="10.4" fill="currentColor" fill-opacity="0.45" />{/if}
        <g fill="none" stroke="currentColor" stroke-width="1.4" stroke-linejoin="round">
          <rect x="1.8" y="2.8" width="12.4" height="10.4" rx="1.2" />
          <path d="M8 2.8v10.4" />
        </g>
      </svg>
    </button>
  {/each}
</span>

<style>
  /* As the compiler picker's button, in three, with a line between them. */
  .switch {
    height: 30px;
    display: inline-flex;
    border: 1px solid rgba(255, 255, 255, 0.18);
    border-radius: 6px;
    background: rgba(255, 255, 255, 0.06);
    overflow: hidden;
  }
  button {
    width: 34px;
    padding: 0;
    display: inline-flex;
    align-items: center;
    justify-content: center;
    border: none;
    background: transparent;
    color: var(--text-dim);
    cursor: pointer;
  }
  button + button {
    border-left: 1px solid rgba(255, 255, 255, 0.18);
  }
  button:hover:not([aria-pressed="true"]) {
    background: rgba(255, 255, 255, 0.12);
    color: var(--text-bright);
  }
  /* Only its icon is brighter. Clicking the layout in use does nothing, as
     the selected tab. */
  button[aria-pressed="true"] {
    color: var(--text-bright);
    cursor: default;
  }
</style>
