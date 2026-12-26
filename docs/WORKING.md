# Working on kava-compiler

How the compiler is worked on: Steve's standing calls, the order of work,
and the day-to-day commands. The language is [LANGUAGE.md](LANGUAGE.md),
the layers are [ARCHITECTURE.md](ARCHITECTURE.md), the band's design and
where it stands are [BAND.md](BAND.md) and queue item q283, the front
end's is [FRONT_END.md](FRONT_END.md), the gates are
[GATES.md](GATES.md), and races are [RACES.md](RACES.md). Owed work is the
queue (`shale cookbook:queue.shale queue=kava do=list`); landed work is git.

## Steve's standing calls

When a decision touches one of these, the call is already made.

- **Roc is seed and opponent, nothing more** (12-14): "Roc can't hold us
  back." "We OWN this codebase. If mistakes were made, we will fix them down
  to the very root." Reading Roc's code is fine for exact external facts
  (encodings, node's print format, float algorithms).
- **Every layer is ours to fix** (12-21): "We own the entire codebase. If
  something in ANY layer is broken, we fix it. We don't paper over
  problems." No layer is frozen, the middle included: a wrong type is
  changed where it lives.
- **Share until you must diverge** (12-21): "The ideal compiler holds
  things that are the same in the same structures up until the point we
  need to diverge." Two divergences are real: the backends, and static
  versus JS-like dynamic code. That holds for layers (don't split a layer
  before a fact needs it) and for types (a slot where one part varies,
  never a parallel type): kava is one language, and its fallback to
  JavaScript gets a type parameter, not a second tree (q316).
- **Oracles change deliberately** (12-15: "make sure that oracles are
  changed intentionally and not accidentally"): by scripts/oracle_regen.shale,
  the reason in the commit ([oracles/README.md](../oracles/README.md)).
- **Explicit over convenient** (12-10: "I prefer explicitness over
  convenience."): almost no polymorphic variants; tags where they buy
  exhaustiveness; a representation sits behind a small module, one home each.
- **Numbers are pragmatic** (12-14/15): LANGUAGE.md is their home; a known
  divergence is held by name.
- **Gates are designed, not accumulated** (12-10): each states the risk it
  covers and its cost (GATES.md).
- **Both backends complete, eventually;** the OCaml playground replaces the
  Roc one at the same address.
- **The middle holds intent; each backend decides its machine code**
  (12-17): "The middle layers should have a common representation of the
  programmer's intent as expressed in kava. The wasm and x86 should make
  quite independent decisions of how to turn this into machine code. There
  will be some places we need to compromise here, but don't immediately
  accept compromises." So lowering_facts states facts, never a target's
  choice; when a shared decision would cost one backend, look for the split
  first. Layouts favour the common case, and keep the door open to
  per-program layout later ("We're not ready for that yet").
- **Programs drive features** (12-15): "If none of our benchmark programs or
  playground programs or soccer/campfire/queens examples motivate the need
  for a JS feature, we should be highly skeptical of it and just refuse it
  for now. As long as we clearly refuse things now, I don't mind gaps that
  are only theoretical in nature." And 12-18: "Kava must solve every problem
  JS solves, just not in every way JS solves it."
- **Strings should be easy** (12-21): "If strings start getting convoluted,
  step back immediately and look at types." The types come first: each
  method's receiver, arguments, answer, role and stops are one closed
  variant, Builtin_table.text_method, and a layer matches on it. Stop and
  look at the types when a method is special-cased by name outside it, a
  fix adds a flag or an option field, a second fix lands on the same
  method, or a commit grows past its clump.
- **Code without a sound design leaves** (12-25): "We keep letting things
  become a liability. We have already proven that we can generate a bunch of
  tests for try/catch/throw. But we don't have a fundamentally good design
  for try/catch/throw in the compiler." Code we keep is on the one path (one
  grammar, the middle, the band, each backend reading the tree) and has a
  design we would write today; everything else is a liability. A feature
  with no such design leaves whole: refused by name, with its code and its
  programs deleted, not rewritten to stay alive. Its tests are cheap to make
  again when its column comes, and git keeps the old ones.
- **A correct destination, not a smooth transition** (12-26): "We are
  after a correct destination, not a smooth transition." A transition held
  to agreeing with the old code makes the old code's mistakes the new
  code's specification, pays for the old system, the new one and the bridge
  between them (two readers merged by offset, cross-checks, scaffolding),
  lets the bridge bend the design (the parser's refusal of a function in a
  clause existed only so the VM's blanked text numbered functions alike),
  grows each step's cost with the old system, and never ends. So the
  destination is built narrowly and correctly, one column end to end, and
  everything outside the built columns is refused by name; a column
  replaces refusals. Steve, the same day: "A passing test on broken code is
  way more harmful than a simple refusal test that acknowledges we are in
  the process of a rewrite." Working on it is q362.
- **Engaged, each real design decision is one short question with a strong
  lean;** away, decide and record where each lives. Language changes and
  anything hard to undo wait for Steve. Thoroughness over speed.

## The order of work

**Name what a step depends on, and settle that first.** Steve 12-14: "If we
make mistakes, they compound very quickly in a compiler. On the other hand,
if we get things right early, a lot of our compiler will just be correct and
fast by construction. Fast in all senses--we want ocaml itself to compile
quickly, ocaml to compile kava quickly, and the kava targets to run fast.
Correctness is table stakes too."

**A principle decision gets its inventory the same day** (Steve agreed
12-22). A decision applied only to the code in front of us leaves its
opposite alive everywhere else: "kava is its own language" (12-21) became
renames while LANGUAGE.md still called kava a JavaScript subset. So when
Steve decides a principle, a short note the same day lists every place its
opposite lives (code, docs, gates, tests), found by search, each with a
proposed fate, and proposes a grep gate wherever one can hold the
principle. Nothing moves before his ack; then each fate becomes a queue
item.

**The code's shape is not intent** (Steve 12-22: "The remedy here is to
ask questions and be skeptical of the code."). A session starts from the
code as it is, and a structure inherited from the Roc port reads as a
decision when it may be an accident. Before building on a structure, ask
whether we would write it today.

**Types are the design, and they change freely** (Steve 12-25: "We need to
change types aggressively to improve the compiler. The simpler we make the
types, then the less surface area there will be for bugs."). Each layer
holds values of one type, and every transformation goes from one layer's
type to the next's (ARCHITECTURE.md's layer rule). A type change needs no
note to Steve. It gets a brief design note on the types (the type now, the
type proposed, the illegal states each allows), reviewed by a cold review
agent before code. A deep decision, one that sets the language or a
layer's shape for a long time, still goes to Steve. A new tool or check
names its need first: the moment an agent needs it, and what answers that
moment today.

**Rows, not columns** (12-19). The compiler is a grid: each row is a layer
(parsing, the middle, the band), each column a family of the language
(scalars, strings, records). Growing one feature down every layer at a time
made the design reactive: "I don't want to be a slave to our past mistakes.
That's not efficient." Design a layer's types for its whole breadth, then
build the next layer against them; order the families on purpose. "Focus on
OCaml types above all else. Once the types are sane, the functions will be
pretty mechanical to write."

**Every step ends in something checkable:** an agreed note, a type that
compiles, an exact artifact that holds, or a deletion. A layer's temporary
oracles are scaffolding, listed in the queue with what removes them.

**Races drive optimizations at the correct layer** (12-19): "we can't just
bolt on solutions to the codebase one race at a time. We have to let each
race drive changes at the correct layer of the compiler."

**Reviews:** non-trivial design and code gets a review against a careful
brief (Steve 12-20), written before the code, revised after; the brief names
the known unknowns. Review agents are cheap, so use
them liberally (Steve 12-25: "We have plenty of tokens for review agents,
so you can use reviews pretty liberally."). They only read: the writing,
the design and the commits stay with the session. Each finding is written
as three things before any code moves: the symptom, the fact that was wrong,
and where that fact lives. A fix that would add a copy of the fact goes to
Steve as a question, not into a commit (Steve 12-21, after q325's review
patched four symptoms where they showed: q327 to q330).

**The review brief.** One review agent, read-only, kept for a run of
commits (a lane): the first brief starts it, each later one is sent to it.
Gates and commits stay with the session. Each brief fills these slots:

1. **Simplicity first** (Steve 12-22: "The review agent needs to evaluate
   changes for simplicity"). The reviewer answers before anything else:
   - Does each fact the commit touches live in one place afterwards? Name
     any fact that now has two homes: code and a comment, code and a doc,
     two lists, a check comparing two copies.
   - What did the commit delete? A commit that adds code, docs or tests
     without removing any is suspect until the brief says why nothing could
     go ("We can't have constant drift. We can't keep repeating the same
     mistakes.").
   - Is there a simpler shape that meets the same obligation? A type in
     place of a list a caller must remember; a match with no fallback arm in
     place of an "anything else" case.
2. **The premise** (Steve agreed 12-22): for each module the diff
   touches, would we write it today, and does it contradict
   ARCHITECTURE.md or LANGUAGE.md? A module that fails is a finding even
   when the diff is clean.
3. **The fact behind it:** the queue item and the fact that drove the
   change (a bug, a measured cost, a stated rule). A part of the diff with
   no fact behind it is a finding.
4. **Read first:** the commit (`git show <hash>`), then the files and
   functions to open, in order, and the scripts to reuse.
5. **What should hold:** the invariants the change claims, each with where
   it is enforced (a type, a gate, an oracle) or "taste".
6. **Known unknowns:** written before the code, revised after it with the
   surprises.
7. **Repeated mistakes to look for:** a comment or doc restating code; a
   stale comment left by a codemod; a rename or delete by substring; a
   change made for symmetry; a special case beside a list instead of in it;
   docs describing mechanism (LANGUAGE.md holds rules, never mechanism).
8. **Out of scope:** what not to report, and why.
9. **How to report:** most severe first, each finding as the paragraph
   above says.

## What works, kept on purpose

Steve 12-22: "We need to reinforce the positive as well as correcting
things that still aren't working right." These practices are working, and
each stays standing practice. Each has one home, and this table points
to it.

| Practice | Its home | The commit that showed it |
|---|---|---|
| A review lane that asks about simplicity first | The review brief, slot 1 | 808c0202, the review of e236bc71: a total match in place of a list |
| A commit that deletes more than it adds | The review brief, slot 1 | 1ed5ba93 (q337): 41,224 lines out, 39,511 in |
| A builtin family as one closed variant | "Strings should be easy", above | 308f0733: the string methods as one variant |
| A program's frozen outputs as its one verdict | oracles/README.md | 1ed5ba93 (q337) |
| A tidy commit after each feature commit, refactoring earlier work as smells show | This row | 3bb0ec6b: the band's Text_number conversion goes |

## Day to day

From a kava-compiler checkout, all through Shale:

- **After each edit:** `shale scripts/build.shale` (dune build and the
  name lint, seconds).
- **Gates:** `shale gates.shale` every commit (about 2 minutes), `shale
  gates.shale full=1` before a push (about 4; GATES.md, "The two tiers";
  `take_outcomes=1` writes deliberate outcome moves). Never run them in the background while
  editing or building the same checkout: the dune builds collide.
- **Oracles:** after editing a program's source or a printer,
  `shale scripts/oracle_regen.shale` (seconds): it reprints every oracle
  the port prints, names what moved, and runs the oracle gates.
- **Commit and push:** stage everything, pass the gates (full=1 before a
  push), then
  `shale scripts/commit.shale message=<file> all=1` (commit_check wants
  "Refused for now:" and "Expected:" lines for moved artifacts, and a
  "Grid:" line naming the squares of BAND.md's grid the commit moves) and
  `shale scripts/push.shale` (it pushes only a gated tree; q307: the first
  push right after a gate run may fail, and a retry passes).
- **Races:** `shale benchmark_races/run_wasm_race.shale race=<name>`
  (RACES.md).
