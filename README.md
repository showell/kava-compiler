# kava-compiler

The kava compiler, being ported from Roc to OCaml. The Roc original is a
compiler for Kava. Kava is a cousin of TypeScript: familiar JavaScript
syntax, with types and constraints the compiler enforces, compiled to
native code and WebAssembly. Kava is still mostly a research project, but
we have built non-trivial toy apps from it. The port starts with the parser (its lexer, parser, class desugaring, scope layout and
name resolution). Each layer was first translated to OCaml mechanically, by a
transpiler (`transpiler/`), held to the Roc's oracles, then cut over to
`front_end/`, where it is owned and improved by hand. Every layer of the
front end is cut over. `generated/` holds what the transpiler writes for
the layers not yet cut over (kava's middle, U1 to U3, and the VM), which
gate 4 writes again and holds byte for byte.

## What is here

- `front_end/`: the lexer, parser, class desugaring, scope layout and
  name resolution, owned by hand.
- `generated/`: the transpiler's output for the layers not yet cut over.
- `commands/`: the programs a person runs (`tree`, `resolve_corpus`,
  `js_vm`, `js_canvas`); `checks/`: the oracle compares and invariant
  checks the gates run.
- `transpiler/`: the transpiler, Roc to OCaml, and its own checks.
- `roc_builtins/`: the support library `roc`. It gives each Roc builtin that the
  translated code calls Roc's exact meaning. Each one is in its own module:
  `Rlist` (List, a persistent vector), `Rstr` (Str), `U8`, `U32`, `U64`,
  `I64`, `F64`, `Rdict` (Dict), `Rset` (Set) and `Rbox` (Box). When Roc
  crashes, the library raises `Roc.Crash.Crash`.
- `docs/builtins.md`: the library's allow-list. It lists every builtin the
  parser calls, with its meaning in Roc and its home here. The library
  implements exactly these. A builtin missing from the list is missing from
  the library, so code that calls one fails to compile.
- `test/`: a test for each builtin, edge cases included.
- `oracles/`: what the Roc compiler's front end prints for the parser's
  corpus (tokens, the tree before and after name resolution), which the
  port is held to byte for byte; `oracles/README.md` says the layout.
- `scripts/refresh_oracles.shale` writes the oracles again from a
  roc-js-interpreter checkout; `scripts/oracle_coverage.shale` reports
  which token and node kinds they reach.
- `docs/PLAN.md`: the plan for the port. `docs/GATES.md`: the gates.

## Building

With OCaml 4.14 and dune 3.14, standard library only:

    dune build
    dune test

Warnings are errors. The gates (docs/GATES.md) are a Shale script, run
from the repository's root:

    shale gates.shale
    shale gates.shale coverage=1    with the oracles' coverage report

## Authorship

The code is written by AI coding agents (Claude), with human supervision.

## License

The Universal Permissive License (UPL), Version 1.0; see [LICENSE](LICENSE).
