# kava-compiler

> **Deprecated (12-26).** kava-compiler is no longer developed. Kava starts
> fresh at [github.com/showell/kava](https://github.com/showell/kava). This
> repository stays as a reference to crib from, carefully: much of it is
> debt from two iterations (structures carried over from the Roc port, a
> second grammar in the reader, a VM that runs JavaScript-like text), so
> nothing here moves to the new repository without a design of its own.
> Its open queue was cleared the same day; git keeps the items.

The compiler for Kava, in OCaml. Kava is a cousin of TypeScript: familiar
JavaScript syntax, with types and constraints the compiler enforces,
compiled to WebAssembly and native x86-64, and run by its VM. Kava is still mostly
a research project, but we have built non-trivial toy apps from it.
docs/ARCHITECTURE.md says how the compiler is laid out.

## What is here

- The compiler, layer by layer (docs/ARCHITECTURE.md): `front_end/`,
  `middle/`, `lowering_facts/` (docs/BAND.md), and the backends `wasm/` and `x86/`
  (docs/X86.md); `stop_texts/` and `number_table/`, what the backends share.
- `vm/`: the VM, which runs kava programs; `roc_builtins/`: the support
  library `roc`, Roc's builtins with Roc's meanings, which the front end
  and the VM call.
- `commands/`: the programs a person runs (`kava_to_wasm`, `kava_to_x86`,
  `js_vm`, `tree`, ...).
- `checks/`, `scripts/`, `gates.shale`: the gates (docs/GATES.md);
  `test/`: the unit tests.
- `oracles/`: every layer's oracles (oracles/README.md); `test_programs/`:
  the programs they hold.
- `benchmark_races/` and the benchmark programs: the races (docs/RACES.md).
- `docs/LANGUAGE.md`: Kava as a language: what a program may write, what
  the compiler proves, what each refusal asks for.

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
