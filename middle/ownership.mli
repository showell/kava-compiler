(* KavaScript's ownership rules, judged on the program's tree: the subset's
   own parse of the program with every addition blanked out, each byte where
   it was, so the reader's offsets place its facts on the tree's nodes. Roc
   oracle: KavaOwnership (kava/roc/KavaOwnership.roc); its header states the
   model, mutable value semantics with no lifetimes. *)

(* How the tree reads each `expect`: as ordinary code of the top level, its
   keyword alone blanked out (the tree the rules judge), or deleted whole
   (the compilers' tree, as strip mode writes none). *)
type expects = Expects_as_code | Expects_cut

(* The text the parse reads: the reader's text with every addition blanked
   out, and each `expect` read as [expects] says. *)
val blanked_text : Reader_facts.t -> expects -> string

(* The program a reader read, as the compiler reads it: the parse of
   [blanked_text], its names resolved; or the parse's refusal. *)
val parse_blanked : Reader_facts.t -> expects -> (Resolve.resolved_program, Refusal.t) result

(* The ownership rules judged on a reader's tree: what they found, or the
   first refusal. Every walk over an input-sized list or chain is a loop,
   and every recursion is bounded by the parser's nesting limit
   (Parser_basics.nesting_limit), so no program the parser accepts runs it
   out of stack. [uses] is the program's Global_uses (Kava_program.owned
   makes it once). *)
val found : Reader_facts.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found, Refusal.t) result

(* [found], with every spend the walk made of an owned variable (Owned or
   Owned_const), each its variable and line, from the walk's own record of
   spending (Ownership_paths.spend), kept apart from the handovers it
   records: the handover census (checks/compare_found.ml) holds the two to
   each other. A loop's body is walked again, so a spend may be listed more
   than once. *)
val found_with_spends :
  Reader_facts.t -> Resolve.resolved_program -> uses:Global_uses.t -> (Ownership_facts.found * (Binding.t * int) list, Refusal.t) result
