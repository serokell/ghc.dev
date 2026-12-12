// Vim mode, for every CodeMirror editor on the page. It is most of the
// editors' code, so it is loaded the first time it is turned on.

import { Facet, type Extension } from "@codemirror/state";
import type { EditorView } from "@codemirror/view";

let vim: typeof import("@replit/codemirror-vim") | undefined;
let withStatus: Extension | undefined;
let withoutStatus: Extension | undefined;

export async function loadVim(): Promise<void> {
  if (vim) return;
  vim = await import("@replit/codemirror-vim");
  withStatus = vim.vim({ status: true });
  withoutStatus = vim.vim({ status: false });
  defineTabCommands(vim.Vim);
}

// Nothing until loaded. `status` shows the mode in a line under the editor,
// which small fields leave out: their block cursor shows it.
export function vimExtension(enabled: boolean, status: boolean): Extension {
  return (enabled && (status ? withStatus : withoutStatus)) || [];
}

// Switching tabs, as Vim does: gt goes to the next tab, {count}gt to tab
// {count} (from 1), gT to the previous one and {count}gT back {count} tabs,
// all wrapping around; :tabn[ext] [N] and :tabp[revious] [N] do the same.
// The library knows nothing of tabs, so it calls whoever has them. Only an
// editor with `vimTabs` (the modules') has tabs: in the others, as in a Vim
// of their own with one tab, the commands stay put.
export const vimTabs = Facet.define<boolean, boolean>({ combine: (values) => values.some(Boolean) });
export type TabMove = { to: number } | { by: number };
// Returns whether there was a tab to move to.
type TabHandler = (move: TabMove) => boolean;
let tabHandler: TabHandler | null = null;

export function onTabMove(handler: TabHandler): () => void {
  tabHandler = handler;
  return () => {
    if (tabHandler === handler) tabHandler = null;
  };
}

export function moveTab(move: TabMove): boolean {
  return tabHandler?.(move) ?? false;
}

type VimApi = typeof import("@replit/codemirror-vim").Vim;
type VimEditor = Parameters<Parameters<VimApi["defineEx"]>[2]>[0];

function defineTabCommands(Vim: VimApi) {
  const hasTabs = (cm: VimEditor) => (cm as unknown as { cm6: EditorView }).cm6.state.facet(vimTabs);
  // An editor without tabs is its only tab: there is nowhere to go, but
  // it is tab 1.
  const move = (cm: VimEditor, m: TabMove) => (hasTabs(cm) ? moveTab(m) : !("to" in m) || m.to === 1);

  Vim.defineAction("tabNext", (cm, args) => {
    move(cm, args.repeatIsExplicit ? { to: args.repeat } : { by: 1 });
  });
  Vim.defineAction("tabPrevious", (cm, args) => {
    move(cm, { by: -(args.repeat || 1) });
  });
  Vim.mapCommand("gt", "action", "tabNext", {}, { context: "normal" });
  Vim.mapCommand("gT", "action", "tabPrevious", {}, { context: "normal" });

  // The count after an ex command: null if there is none, NaN if it isn't
  // a whole number. The library leaves argString out when there is none.
  const count = (argString: string | undefined) => {
    const text = (argString ?? "").trim();
    if (text === "") return null;
    return /^\d+$/.test(text) ? Number(text) : NaN;
  };
  // As Vim reports errors: in red, under the editor.
  const error = (cm: VimEditor, message: string) => {
    const note = document.createElement("div");
    note.className = "cm-vim-message";
    note.style.color = "var(--error)";
    note.textContent = message;
    cm.openNotification(note, { bottom: true, duration: 5000 });
  };
  const ex = (cm: VimEditor, n: number | null, to: (n: number | null) => TabMove) => {
    if (Number.isNaN(n)) error(cm, "E474: Invalid argument");
    else if (!move(cm, to(n))) error(cm, "E16: Invalid range");
  };
  Vim.defineEx("tabnext", "tabn", (cm, params) => ex(cm, count(params.argString), (n) => (n === null ? { by: 1 } : { to: n })));
  Vim.defineEx("tabprevious", "tabp", (cm, params) => ex(cm, count(params.argString), (n) => ({ by: -(n ?? 1) })));
}
