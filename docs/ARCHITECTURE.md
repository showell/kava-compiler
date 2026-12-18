# The compiler's architecture

kava-compiler reads a kava program and writes JavaScript, wasm or an
x86-64 executable. This page holds the layers and the rules between them.
Each layer's own doc holds its detail.

## The layers

- **front_end/**: the lexer, the parser, class desugaring, scopes and name
  resolution. Its output is the tree.
- **middle/**: kava's rules, ownership, typing and the trap proofs.
  Its output is `Kava_program.read`, the one record every later layer reads.
  A program it can't prove is refused with kava's reason.
- **lowering_facts/**: facts every backend reads, decided once: each
  node's kind (Node_kinds), the inliner's plans, the traps' census, and the
  memory facts (Escapes, Liveness, Owned_frees, String_counts).
- **wasm/** and **x86/**: the backends. Each writes its own code from the
  same facts (docs/X86.md).
- **vm/**: the VM, which runs kava programs (docs/VM.md).
- **checks/** and the gates: hold each layer's output to its oracles
  (docs/GATES.md).

## Facts and obligations

Each layer adds facts while taking care of obligations (Steve, 12-18). An
obligation is a fact a later layer must make true for an earlier layer's
facts to hold. The last obligation is the code itself. A layer that can't
meet an obligation, for lack of a fact, refuses the program by name and
never guesses.

**An obligation is stated once, beside the facts it protects, and may
have several encodings.** The statement lives in one place, so every
layer that must meet it reads the same words. How it is met belongs to
each layer, so two backends may meet one obligation two different ways.
That is not duplication. Backend independence (the middle holds intent,
each backend chooses its encodings) depends on it.

The worked example: String_counts' header lists every backend's
obligations, the one list. Obligation 2 says no drop may meet a string its
path never made. x86 drops what a skipped branch made at that branch's end.
wasm zeroes its locals and drops at the statement's end, where a drop
skips 0. Both meet the obligation, neither copies the other, and making
them match would be a change with no fact behind it.

## Changes need facts

Working code changes only for a fact: a bug, a measured cost, or a stated
rule that requires the change. Symmetry and tidiness are not reasons. A
claim that something "has to" change traces to the fact that makes it so.
