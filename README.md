# kava-compiler

The kava compiler, being ported from Roc to OCaml. The Roc original is a
compiler for Kava. Kava is a cousin of TypeScript: familiar JavaScript
syntax, with types and constraints the compiler enforces, compiled to
native code and WebAssembly. Kava is still mostly a research project, but
we have built non-trivial toy apps from it. The port starts with the parser (its lexer, parser, class desugaring, scope layout and
name resolution). The front end and the VM were first translated to OCaml
mechanically, by a transpiler, held to the Roc's oracles, then cut over to
`front_end/` and `vm/`, where they are owned and improved by hand. Kava's
middle is written by hand (`middle/`). The transpiler and its output were
deleted on 2026-12-14 and are in git history (docs/PLAN.md).

## What is here

- `front_end/`: the lexer, parser, class desugaring, scope layout and
  name resolution, owned by hand.
- `middle/`: kava's middle, written by hand (docs/MIDDLE.md).
- `lowering_facts/`: the lowering's facts every backend reads (docs/X86.md).
- `wasm/`: the wasm backend; `x86/`: the x86-64 backend (docs/X86.md).
- `vm/`: the VM, owned by hand (docs/VM.md).
- `commands/`: the programs a person runs (`tree`, `resolve_corpus`,
  `js_vm`, `js_canvas`); `checks/`: the oracle compares and invariant
  checks the gates run.
- `roc_builtins/`: the support library `roc`. It gives each Roc builtin that the
  front end and the VM call Roc's exact meaning. Each one is in its own module:
  `Rlist` (List, a persistent vector), `Rstr` (Str), `U8`, `U64`,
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
- `scripts/oracle_coverage.shale` reports which token and node kinds the
  oracles reach.
- `docs/ARCHITECTURE.md`: the layers and the rules between them: facts,
  obligations stated once, encodings each layer's own.
- `docs/PLAN.md`: the plan for the port. `docs/GATES.md`: the gates.
- `docs/X86.md`: the x86-64 backend: what it is, the facts it shares with
  wasm and the obligations they put on every backend, and its steps.
- `docs/LANGUAGE.md`: the reference for Kava as a language: what a program
  may write, what the compiler proves, what each refusal asks for, and
  whether each rule is built here, held by the oracles, or decided.
- `docs/ITEM_LOANS.md`: the approved design for lending an array's item to
  a call, `f(lent xs[i])`, and the ownership fixes it rests on; not built.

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
