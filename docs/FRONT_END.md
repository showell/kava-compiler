# The front end: one grammar for kava

Decided (Steve 12-25, q356): kava's text is read by one grammar, the front
end's, into kava's tree, and each annotation is a typed field of the node
it describes. The work starts after q341. ARCHITECTURE.md holds the layer
rule this serves; LANGUAGE.md holds the syntax itself.

## What it replaces

Today the middle reads the text twice:

| Pass | What it reads | What it gives |
|---|---|---|
| The reader (`Kava_reader` and the `Reader_*` modules, `Type_syntax`, `Type_aliases`) | kava's tokens, with kava's grammar: types, cost claims, holds, contracts, ghost code and expects | `Reader_facts.t`, lists of facts keyed by token index or byte offset, the text and its tokens, and the spans of kava-only syntax |
| The front end, called from the middle (`Ownership.parse_blanked`) | the text with that kava-only syntax blanked out: a JavaScript program | a JavaScript tree, which `One_effect.kava_tree` turns into kava's |

The middle's modules then join the two by position. This allows three
illegal states. The two grammars can drift apart, and only running both
finds it. An annotation is a list entry looked up by offset, not a field of
its node. The text and its tokens travel past the front end, so any later
layer can reach back to characters.

## The target

- **The front end** is one function from the text to kava's tree. Each
  annotation is a field of its node: a declaration's type, a function's
  cost claim and contract, a parameter's hold, and ghost code marked on
  its node. An expect is a statement.
- **The middle** takes that tree alone, with no text, no tokens and no
  `Reader_facts`. Anything it reads from the source today (a trap's
  message, a refusal's place) comes from the tree.
- **What goes:** the reader and its grammar, the blanking, `strip_cuts`,
  `Ownership.parse_blanked`, and the conversion from a JavaScript tree to
  kava's.

Moving the reader into the front end unchanged was the alternative. It
would meet the layer rule at the boundary while keeping both grammars, so
it is not the target.

## The order

1. q341 removes JavaScript from the compiler: the strip and checked mode
   go, and `checked_edits` with them, which leaves the blanking as the one
   reader of `strip_cuts` outside the reader.
2. A brief design note on the tree's annotations across the whole
   language, rows before columns, reviewed by a cold review agent.
3. The front end grows kava's grammar, and the middle's modules move from
   `Reader_facts` lookups to node fields, one family of annotations at a
   time, until `Reader_facts` is empty and goes.
