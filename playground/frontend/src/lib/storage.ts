// Remembers the playground between visits. Storage can be missing or throw
// (private windows, blocked site data), so every access is guarded, and the
// page works the same without it.

const key = "ghc.dev/playground";

export interface Saved {
  modules: { name: string; source: string }[];
  trash: { name: string; source: string; index: number }[];
  stdin: string;
  // The Inputs tab's arguments and environment, as typed.
  args: string;
  env: string;
  notebook: string[];
  vim: boolean;
  // The id of the compiler picked last.
  compiler: string | null;
  // The flags that every load has: dumps, and what they suppress.
  flags: string[];
  // Which panels are shown: both, or one of them.
  layout: Layout;
}

export type Layout = "both" | "editor" | "output";

export function load(): Partial<Saved> {
  try {
    const value = JSON.parse(localStorage.getItem(key) ?? "{}");
    return typeof value === "object" && value !== null ? value : {};
  } catch {
    return {};
  }
}

export function save(saved: Saved): void {
  try {
    localStorage.setItem(key, JSON.stringify(saved));
  } catch {
    // Not saved; nothing else to do.
  }
}
