(* The early calls rule: no top-level code reads a top-level `let`, `const`
   or class before its declaration has run, directly or through any
   function it may run then; JavaScript throws there (its temporal dead
   zone). Roc oracle: KavaRules.early_calls_held
   (kava/roc/KavaRules.roc:622-847), made sound where the Roc's misses
   (the owner's policy: the Roc is the seed, and kava refuses what it can't
   prove): the Roc follows only calls of top-level declared functions by
   name, and counts only `const`.

   The program runs its top-level statements in order, each declarator of
   a declaration its own step. At a step, what may run is its own code
   (never a function's body, which only makes a value), each function it
   calls directly (a declared function or a `const` bound to a function,
   by name, `new` included, or a function written in place and called
   there), and so on through their bodies. Any other call (a method, a
   callback's caller, a `let` called) may run any function whose value may
   have reached a place by then: one used as a value anywhere (passed,
   stored, returned, a shorthand), from the step its value exists and that
   use may have run. `typeof f` reads `f` without making it reachable. A
   call of `console`'s or `Math`'s members, and of a global function,
   runs no function of the program.

   The first step, in order, that may read a top-level binding declared at
   it or after it is refused at [Early_calls], at its first such read or
   call in written order, naming the earliest such declaration. One walk of
   the tree, then one walk of the functions, each visited once. *)

val early_calls_held : Resolve.resolved_program -> (unit, Refusal.t) result

(* The case rule: a `let` or `const` declared in a switch's case is that
   case's own; a read or a write of it from another case is refused at
   [Early_calls], naming the line that declares it (JavaScript throws
   there, and kava has no not-yet-declared state). The first such use in
   written order is named. *)
val case_declarations_held : Resolve.resolved_program -> (unit, Refusal.t) result
