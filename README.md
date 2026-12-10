# kava-compiler

The kava compiler, being ported from Roc to OCaml. The Roc original is a
compiler for KavaScript, a typed sibling of a JavaScript subset. The port
starts with the parser (its lexer, parser, class desugaring, scope layout and
name resolution). The Roc is translated to OCaml mechanically, by a transpiler,
and the generated code is never edited by hand.

## What is here

- `lib/`: the support library `roc`. It gives each Roc builtin that the
  translated code calls Roc's exact meaning. Each one is in its own module:
  `Rlist` (List, a persistent vector), `Rstr` (Str), `U8`, `U32`, `U64`,
  `I64`, `F64`, `Rdict` (Dict), `Rset` (Set) and `Rbox` (Box). When Roc
  crashes, the library raises `Roc.Crash.Crash`.
- `docs/builtins.md`: the library's allow-list. It lists every builtin the
  parser calls, with its meaning in Roc and its home here. The library
  implements exactly these. A builtin missing from the list is missing from
  the library, so code that calls one fails to compile.
- `test/`: a test for each builtin, edge cases included.

## Building

With OCaml 4.14 and dune 3.14, standard library only:

    dune build
    dune test

Warnings are errors.

## Authorship

The code is written by AI coding agents (Claude), with human supervision.

## License

The Universal Permissive License (UPL), Version 1.0; see [LICENSE](LICENSE).
