<script lang="ts">
  // Text that can be long, such as what a program prints, in rows of a
  // fixed height, of which only those in view are in the DOM. A line longer
  // than the width is broken into rows, so that every row is one line high.
  // Like a terminal, the view follows the end as text arrives, unless the
  // visitor has scrolled up.
  //
  // Text that grows (by appending) is indexed from where the last index
  // stopped, so that streaming output costs only what is new.
  import { tick, untrack } from "svelte";
  import { codeUrl, splitCodes } from "./error-codes";

  interface Props {
    text: string;
    // At most this many rows high, and as high as the text below that.
    maxRows?: number;
    // As high as the text, but it shrinks in a parent (a flex column) that
    // is shorter. Without this or maxRows, the view fills its parent.
    fit?: boolean;
    // Links GHC's error codes ([GHC-83865]) to their pages, for GHC's own
    // messages, but not what a program prints.
    codes?: boolean;
    label: string;
  }

  let { text, maxRows, fit = false, codes = false, label }: Props = $props();

  // Every row's height and line height (--row-height below), whatever the
  // font's own.
  const rowHeight = 20;
  // Rows rendered beyond those in view, so that scrolling doesn't show gaps.
  const overscan = 20;
  const tabStop = 8;

  let viewport = $state<HTMLDivElement>();
  let probe = $state<HTMLSpanElement>();
  let width = $state(0);
  let viewportHeight = $state(0);
  let scrollTop = $state(0);
  // Whether the view is at the end, and so follows it.
  let following = true;

  // The width of a character: the font is monospace.
  let charWidth = $derived.by(() => {
    void width;
    return probe ? probe.getBoundingClientRect().width / probe.textContent!.length : 0;
  });
  let columns = $derived(charWidth > 0 ? Math.max(1, Math.floor(width / charWidth)) : 0);

  // The index: where each row starts in the text. A row ends where the
  // next starts, less the newline if there is one. Not state: `rows` and
  // `version` say when it changes.
  let starts: number[] = [0];
  let indexed = 0;
  let indexedColumns = 0;
  let column = 0;
  // The indexed text, to tell whether new text extends it.
  let indexedText = "";
  let rows = $state(0);
  let version = $state(0);

  function reindex(text: string, columns: number) {
    const extends_ =
      columns === indexedColumns && text.startsWith(indexedText);
    if (!extends_) {
      starts = [0];
      indexed = 0;
      column = 0;
      indexedColumns = columns;
      following = true;
    }
    for (let i = indexed; i < text.length; i++) {
      const c = text.charCodeAt(i);
      if (c === 10) {
        starts.push(i + 1);
        column = 0;
        continue;
      }
      const w = c === 9 ? tabStop - (column % tabStop) : 1;
      if (column > 0 && column + w > columns) {
        starts.push(i);
        column = 0;
      }
      column += c === 9 ? tabStop - (column % tabStop) : 1;
      // A surrogate pair is one character.
      if (c >= 0xd800 && c < 0xdc00) i++;
    }
    indexed = text.length;
    indexedText = text;
    // A final newline ends the last row; it doesn't start an empty one.
    rows = text.length === 0 ? 0 : starts.length - (text.endsWith("\n") ? 1 : 0);
    version++;
  }

  // Only the text and the width say when to index: indexing reads the
  // state it writes (version++).
  $effect(() => {
    const [t, c] = [text, columns];
    if (c > 0) untrack(() => reindex(t, c));
  });

  function row(i: number): string {
    const start = starts[i];
    let end = i + 1 < starts.length ? starts[i + 1] : text.length;
    if (end > start && text.charCodeAt(end - 1) === 10) end--;
    const s = text.slice(start, end);
    if (!s.includes("\t")) return s;
    let out = "";
    let col = 0;
    for (const ch of s) {
      const n = ch === "\t" ? tabStop - (col % tabStop) : 1;
      out += ch === "\t" ? " ".repeat(n) : ch;
      col += n;
    }
    return out;
  }

  let first = $derived(Math.max(0, Math.floor(scrollTop / rowHeight) - overscan));
  let last = $derived(Math.min(rows, Math.ceil((scrollTop + viewportHeight) / rowHeight) + overscan));
  let visible = $derived.by(() => {
    void version;
    const shown = [];
    for (let i = first; i < last; i++) shown.push({ i, text: row(i) });
    return shown;
  });

  function onscroll() {
    if (!viewport) return;
    scrollTop = viewport.scrollTop;
    following = viewport.scrollTop + viewport.clientHeight >= viewport.scrollHeight - rowHeight;
  }

  // At the end when text arrives, and when the view changes height (as when
  // the stderr view below it appears).
  $effect(() => {
    void version;
    void viewportHeight;
    if (!following) return;
    tick().then(() => {
      if (!viewport) return;
      viewport.scrollTop = viewport.scrollHeight;
      scrollTop = viewport.scrollTop;
    });
  });
</script>

<!-- No space between the sizer and the probe: it would be a line of its
     own below the rows, and make the view scroll. -->
<div
  class="viewport"
  class:fill={maxRows === undefined && !fit}
  class:fit
  style:height={maxRows !== undefined ? `${Math.min(rows, maxRows) * rowHeight}px` : fit ? `${rows * rowHeight}px` : null}
  bind:this={viewport}
  bind:clientHeight={viewportHeight}
  {onscroll}
  style:--row-height="{rowHeight}px"
  role="log"
  aria-label={label}
  tabindex="-1"
>
  <div class="sizer" style:height="{rows * rowHeight}px" bind:clientWidth={width}>
    <div class="rows" style:transform="translateY({first * rowHeight}px)">
      {#each visible as r (r.i)}
        <div class="row">
          {#if codes}
            {#each splitCodes(r.text) as piece}{#if piece.code}<a class="code" href={codeUrl(piece.code)} target="_blank" rel="noopener">{piece.text}</a>{:else}{piece.text}{/if}{/each}
          {:else}
            {r.text}
          {/if}
        </div>
      {/each}
    </div>
  </div><span class="probe" bind:this={probe} aria-hidden="true">{"0".repeat(100)}</span>
</div>

<style>
  .viewport {
    position: relative;
    overflow-x: hidden;
    overflow-y: auto;
    /* The scroll bar takes the same room whether it is there or not, so
       that it appearing doesn't change the width, and with it the rows. */
    scrollbar-gutter: stable;
    scrollbar-width: thin;
    font-family: var(--font-mono);
    font-size: 13px;
  }
  .fill {
    flex: 1;
    min-height: 0;
  }
  .fit {
    flex: 0 1 auto;
    min-height: 0;
  }
  .row {
    height: var(--row-height);
    line-height: var(--row-height);
    white-space: pre;
    overflow: hidden;
  }
  /* As in the Messages tab. */
  .code {
    color: inherit;
    text-decoration: underline;
    text-decoration-color: var(--text-faint);
    text-underline-offset: 3px;
  }
  .code:hover {
    color: var(--text-bright);
    text-decoration-color: currentColor;
  }
  /* At the top, so that it doesn't make the view taller than its rows. */
  .probe {
    position: absolute;
    top: 0;
    left: 0;
    visibility: hidden;
    white-space: pre;
  }
</style>
