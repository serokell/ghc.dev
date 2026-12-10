<script lang="ts">
  import { shortVersion, type CompilerInfo, type Package } from "./compiler";

  interface Props {
    compiler: CompilerInfo;
  }

  let { compiler }: Props = $props();

  let boot = $derived(compiler.packages.filter((p) => !p.hackage));
  let hackage = $derived(compiler.packages.filter((p) => p.hackage));

  // ghc-wasm-meta's GHCs end their version with the day they were built:
  // 9.14.1.20261206.
  let built = $derived.by(() => {
    const day = /\.(\d{4})(\d{2})(\d{2})$/.exec(compiler.ghcVersion);
    if (!day) return null;
    const [, y, m, d] = day.map(Number);
    return new Date(Date.UTC(y, m - 1, d)).toLocaleDateString("en", {
      year: "numeric", month: "long", day: "numeric", timeZone: "UTC",
    });
  });

  let copyNote = $state<string | null>(null);
  let copyTimer: ReturnType<typeof setTimeout> | undefined;

  // For bug reports: the GHC, and the Hackage packages' versions.
  async function copyVersions() {
    const text = [
      `GHC ${compiler.ghcVersion} (wasm32-wasi), ghc.dev playground`,
      ...hackage.map((p) => `${p.name}-${p.version}`),
    ].join("\n");
    try {
      await navigator.clipboard.writeText(text);
      copyNote = "Copied";
    } catch {
      copyNote = "Couldn't copy";
    }
    clearTimeout(copyTimer);
    copyTimer = setTimeout(() => (copyNote = null), 2000);
  }
</script>

{#snippet list(packages: Package[])}
  <ul class="packages">
    {#each packages as p (p.name)}
      <li><span class="name" title={p.name}>{p.name}</span><span class="version">{p.version}</span></li>
    {/each}
  </ul>
{/snippet}

<div class="info">
  <div class="head">
    <h2>GHC {shortVersion(compiler.ghcVersion)}{#if compiler.indexState !== null}{" "}<span class="with">+ packages</span>{/if}</h2>
    <span class="spacer"></span>
    <button class="small-button" onclick={copyVersions}>{copyNote ?? "Copy versions"}</button>
  </div>

  <dl class="facts">
    <dt>Version</dt>
    <dd class="mono-value">{compiler.ghcVersion}</dd>
    <dt>Target</dt>
    <dd class="mono-value">wasm32-wasi</dd>
    {#if built}
      <dt>Built from</dt>
      <dd>ghc-wasm-meta, {built}</dd>
    {/if}
    <dt>Download</dt>
    <dd>{Math.round(compiler.size / 1e6)} MB</dd>
    <dt>Packages</dt>
    <dd>{boot.length} boot{#if hackage.length > 0}{" "}+ {hackage.length} from Hackage{/if}</dd>
    {#if compiler.indexState !== null}
      <dt>Hackage index</dt>
      <dd class="mono-value">{compiler.indexState}</dd>
    {/if}
  </dl>

  {#if hackage.length > 0}
    <section>
      <h3>From Hackage <span class="count">{hackage.length}</span></h3>
      {@render list(hackage)}
    </section>
  {/if}
  <section>
    <h3>Boot packages <span class="count">{boot.length}</span></h3>
    {@render list(boot)}
  </section>
</div>

<style>
  .info {
    flex: 1;
    min-height: 0;
    overflow: auto;
    padding: 18px 20px 24px;
    display: flex;
    flex-direction: column;
    gap: 20px;
  }
  .head {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 6px 12px;
  }
  h2 {
    margin: 0;
    font-size: 20px;
    font-weight: 600;
    color: var(--text-bright);
  }
  .with {
    font-weight: 400;
    color: var(--text-dim);
  }
  .spacer {
    flex-grow: 1;
  }
  .small-button {
    border: 1px solid var(--border-strong);
    background: transparent;
    color: var(--text);
    font-size: 12px;
    padding: 4px 10px;
    border-radius: 4px;
    cursor: pointer;
  }
  .small-button:hover {
    color: var(--text-bright);
    background: var(--tab-hover);
  }

  /* Rows align on the text's baseline, and a fixed line height keeps the
     monospace rows as tall as the others. */
  .facts {
    margin: 0;
    display: grid;
    grid-template-columns: max-content 1fr;
    gap: 4px 20px;
    align-items: baseline;
    font-size: 13px;
    line-height: 18px;
  }
  dt {
    color: var(--text-dim);
  }
  dd {
    margin: 0;
    color: var(--text-bright);
  }
  .mono-value {
    font-family: var(--font-mono);
    font-size: 12.5px;
  }

  section {
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  h3 {
    margin: 0;
    display: flex;
    align-items: baseline;
    gap: 8px;
    font-size: 11px;
    font-weight: 400;
    letter-spacing: 0.08em;
    text-transform: uppercase;
    color: var(--text-dim);
  }
  .count {
    letter-spacing: 0;
    color: var(--text-faint);
    font-variant-numeric: tabular-nums;
  }
  .packages {
    margin: 0;
    padding: 0;
    list-style: none;
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(260px, 1fr));
    border: 1px solid var(--border);
    border-radius: 6px;
    overflow: hidden;
  }
  .packages li {
    display: flex;
    justify-content: space-between;
    gap: 12px;
    padding: 5px 12px;
    margin: 0 -1px -1px 0;
    border-right: 1px solid #262629;
    border-bottom: 1px solid #262629;
    font-family: var(--font-mono);
    font-size: 12.5px;
  }
  /* A name too long for its cell is cut off, fading out before the
     version. The name takes the cell's room up to the version, so a name
     that fits ends before the fade. */
  .name {
    flex: 1;
    min-width: 0;
    overflow: hidden;
    white-space: nowrap;
    mask-image: linear-gradient(to right, black calc(100% - 16px), transparent);
    color: var(--text-bright);
  }
  .version {
    color: var(--text-dim);
    white-space: nowrap;
    font-variant-numeric: tabular-nums;
  }
</style>
