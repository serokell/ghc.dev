# Won't fix

Problems that come from a browser or from upstream rather than from the
playground, and that the playground doesn't fix.

## Safari and WebKit

Firefox (Gecko) and Chrome (Blink) are fine in each case.

**Older Safari isn't supported with 9.14.** dyld grows the function
table as it loads each library, and WebKit's JS `Table.prototype.grow()`
was broken until 314219@main
([WebKit bug 290681](https://bugs.webkit.org/show_bug.cgi?id=290681)).
GHC worked around it by growing the table with the `table.grow`
instruction from a tiny inline module, then dropped the workaround once
WebKit was fixed (commit `0f48735bf5`,
[#27564](https://gitlab.haskell.org/ghc/ghc/-/issues/27564)). The 9.12
dyld still has it; the 9.14 one doesn't. In a Safari without the fix,
9.14 stops at `ghcInit` with `RuntimeError: call_indirect to a signature
that does not match`, and 9.12 works.

**iOS isn't supported.** Every browser there uses WebKit, which on iOS
caps a wasm module at 100,000 exports (`maxExports` in JavaScriptCore's
`WasmLimits.h`). `libHSghc` exports every symbol it defines: 269,868
with 9.12 and 273,718 with 9.14. It fails to compile with `CompileError:
WebAssembly.Module doesn't parse at byte …: Export section's count is
too big`, whichever compiler is picked. Desktop Safari accepts these
modules.

**Safari doesn't trim text in a notebook cell's editor.** `text-box:
trim-both cap alphabetic` on CodeMirror's `.cm-content` should carry
into the `.cm-line` blocks inside it, as it does in the other engines,
and as WebKit means it to; in Safari it doesn't, so the padding that
makes up for the trim makes each cell taller than its lines.
