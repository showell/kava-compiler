# Worked examples: one fact, one place

Every mistake in this compiler's history has the same shape: a fact got a
second copy, and the copies drifted. These examples show the shape: each gives
the copy and what replaced it. Read
them before compiler work. ARCHITECTURE.md holds the rules; this page holds
the cases.

## 1. A rule list became constructors

**The copy.** String_counts' header listed ten obligations a backend
must carry out for each counted string: when to drop it, which scope holds
it, when an append works in place. Each backend's walk derives those
choices from the facts again, so every walk is a copy of one decision, and
the list was what kept the copies honest.

**The moment.** Lowering strings for x86 (463c3ac4), where the walk
counted strings itself beside String_counts.

**What replaced it.** lowering_facts/counted_tree.ml (cec4f114,
297d1dfe) makes the choices constructors: `kept` is
`Given_to_its_place | Until_statement_end | Until_scope_end`, `old_text`
is `Old_kept | Old_dropped`, `append` is `In_place | Joined`. A backend
that folds over the tree reads each decision from its type and can't
decide it again. The list left with the comments; no backend folds over
the tree yet, and git keeps the list (37920240) until one does. A rule
list that callers must remember is a type not yet designed.

## 2. Two walks became total facts

**The copy.** x86 walked a function once to check that the memory facts
read every form in it, then again to lower it. The first walk was a copy
of what the facts themselves know about the forms they read.

**The moment.** x86 step 10 (463c3ac4, 1277ed1c).

**What replaced it.** The memory facts are total (634ebd24): a form they
don't read raises `Facts_refusal.Refused` with its name, never a crash.
x86 walks once, and the refusal is the program's.

## 3. Two encodings are not a copy

**The near-change.** String_counts' obligation 2: no drop may meet a
string its path never made. x86 drops what a skipped branch made at that
branch's end. wasm zeroes its locals and drops at the statement's end,
where a drop skips 0. Seeing them differ, the first reading was that wasm
had to change to match.

**What held.** No fact demanded it. Both encodings meet the one
obligation, and backend independence needs each backend free to choose.
The obligation is stated once, beside its facts (702554a8); the encodings
are each backend's own. A change needs a fact (ARCHITECTURE.md).

## 4. Comments copied the code

**The copy.** Obligation 2 first stated x86's encoding as the
obligation, so wasm, which meets it another way, read as wrong. The port's
provenance headers and cutover notes were copies of git.

**What replaced it.** OCaml holds no comments (Steve, 12-18: "A module's
contract is its types."). checks/no_comments.ml lexes every tracked .ml
and .mli with OCaml's own lexer, and gate 2 fails on any comment. What a
comment said goes into a type or a name; git holds why.

## 5. A memory that drifted became a hook

**The copy.** "Use Shale, not bash" lived as a remembered rule. A
remembered rule loses to habit at the moment of a tactical choice.

**What replaced it.** A hook refuses any shell command that isn't a Shale
launch. The rule no longer needs remembering, so it needs no memory.
An enforced principle shrinks memory.

## 6. Kava is stingy on purpose

**The principle.** Kava must solve every problem JS solves, just not in
every way JS solves it (Steve). One construct per problem means one thing
for every reader to check: the backends, the VM, strip mode, checked mode.
A second way to write the same program is a copy in the language.

**In the compiler.** A construct kava doesn't need is refused by name
(dadd1bc0: console.log's format directives; cbad1172: `||` and `&&`
on non-booleans), never half-supported.
