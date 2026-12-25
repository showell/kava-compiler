# The compiler's architecture

kava-compiler reads a kava program and writes JavaScript, wasm or an
x86-64 executable. This page holds the layers and the rules between them.
Each layer's own doc holds its detail.

## The layer rule

Steve, 12-22: "Each layer transforms values of one OCaml type into values
of the next layer's input type. Each layer should produce literally a value
of a single type. That type might be a record of a tree and a couple lookup
tables, but it should be a type. Even at edges. The input to the compiler
has a single type that is a string of characters. The output of the
compiler is a string of bytes. Every layer is a big function that converts
a value from one type to another."

So each layer is one function from its input type to its output type, and
it reads nothing but its input. A layer never reaches across layers (Steve,
12-22: "the whole concept of layers forbids reaching across layers"): a
fact a later layer needs is carried in every output between them.

## The layers

- **front_end/**: the lexer, the parser, class desugaring, scopes and name
  resolution. Its output is the tree.
- **middle/**: kava's rules, ownership, typing and the trap proofs.
  Its output is one record, `Kava_program.read`.
  A program it can't prove is refused with kava's reason.
- **lowering_facts/**: facts every backend reads, decided once: each
  node's kind (Node_kinds), the inliner's plans, the traps' census, and the
  memory facts (Escapes, Liveness, Owned_frees, String_counts). Its
  counted tree, the band every backend is to read alone, is designed in
  docs/BAND.md.
- **wasm/** and **x86/**: the backends. Each writes its own code from the
  same facts (docs/X86.md).
- **vm/**: the VM (LANGUAGE.md section 1, its readers).
- **checks/** and the gates: hold each layer's output to its oracles
  (docs/GATES.md).

## The middle's record

`Kava_program.read` is the middle's output. Its rules:

- **Keys.** A written node's fact is keyed by its token's byte offset, an
  operation's by (operation, offset), a function's by its number, a
  parameter's by its name's written position. A desugared node is marked
  where it is made and never keyed. There is no general node id; binding
  ids stay inside the middle.
- **One parse.** The compilers' tree is the rules' tree with the top-level
  `expect`s dropped and the program block's captures recomputed.
- **The refusal** is `{ rule; why; position }`, the rules in report order.
  A kava bug is an assertion, never a refusal.
- **Earning.** Each field names the layer that earns it and its reader. The
  record carries facts, not rendered text; a view is a function over it.
- **The typing walk** walks each expression once, in source order. A want
  known before the walk is passed down; only a want learned from a sibling
  is settled after. Its tables are insert-only.

## Facts and obligations

Each layer adds facts while taking care of obligations (Steve, 12-18). An
obligation is a fact a later layer must make true for an earlier layer's
facts to hold. The last obligation is the code itself. A layer that can't
meet an obligation, for lack of a fact, refuses the program by name and
never guesses.

**An obligation is stated once, as a type beside the facts it protects,
and may have several encodings.** OCaml holds no comments (Steve, 12-18:
"A module's contract is its types") but debt markers, `(* debt qNNN: ... *)`,
each naming an open queue item, while the counted tree's transition lasts
(Steve, 12-19), so the statement is a type every
layer that must meet it matches. How it is met belongs to
each layer, so two backends may meet one obligation two different ways.
That is not duplication. Backend independence (the middle holds intent,
each backend chooses its encodings) depends on it.

docs/WORKED_EXAMPLES.md shows these rules on real cases.

## Changes need facts

Working code changes only for a fact: a bug, a measured cost, or a stated
rule that requires the change. Symmetry and tidiness are not reasons. A
claim that something "has to" change traces to the fact that makes it so.
