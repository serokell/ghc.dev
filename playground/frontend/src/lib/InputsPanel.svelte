<script lang="ts">
  // The program's inputs, which runs and notebook lines are given: stdin,
  // the arguments and the environment, on one page. The arguments and the
  // environment are as tall as their lines, up to a third of the page each;
  // stdin takes the rest.
  import { parseEnv } from "./inputs";
  import TextField from "./TextField.svelte";

  interface Props {
    // As typed (lib/inputs.ts).
    stdin: string;
    argsText: string;
    envText: string;
    vimMode: boolean;
  }

  let { stdin = $bindable(), argsText = $bindable(), envText = $bindable(), vimMode }: Props = $props();

  let height = $state(0);
  let cap = $derived(Math.floor(height / 3));

  // Lines of the environment that aren't NAME=value, which are tinted red.
  let leftOut = $derived(parseEnv(envText).leftOut);
</script>

<div class="inputs" bind:clientHeight={height}>
  <div class="label" id="input-stdin">stdin</div>
  <TextField bind:value={stdin} {vimMode} labelledBy="input-stdin" wrap fill />

  <div class="label" id="input-args">Arguments</div>
  <TextField bind:value={argsText} {vimMode} labelledBy="input-args" placeholder={"--verbose\ninput.txt"} maxHeight={cap} />

  <div class="label" id="input-env">Environment</div>
  <TextField
    bind:value={envText}
    {vimMode}
    labelledBy="input-env"
    describedBy="env-left-out"
    placeholder="NAME=value"
    maxHeight={cap}
    wrong={(text) => parseEnv(text).leftOut}
  />
  <!-- What the red says, for screen readers. -->
  <p id="env-left-out" class="hidden">
    {#if leftOut.length > 0}
      {leftOut.length === 1 ? `Line ${leftOut[0]} isn't` : `Lines ${leftOut.slice(0, -1).join(", ")} and ${leftOut.at(-1)} aren't`}
      in the form NAME=value, so {leftOut.length === 1 ? "it is" : "they are"} left out
    {/if}
  </p>
</div>

<style>
  .inputs {
    flex: 1;
    min-height: 0;
    padding: 14px 16px;
    display: flex;
    flex-direction: column;
    gap: 8px;
    overflow: auto;
  }
  /* As the Run tab's stdout and stderr. */
  .label {
    font-size: 11px;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--text-dim);
  }
  .label:not(:first-child) {
    margin-top: 8px;
  }
  .hidden {
    position: absolute;
    width: 1px;
    height: 1px;
    overflow: hidden;
    clip-path: inset(50%);
  }
</style>
