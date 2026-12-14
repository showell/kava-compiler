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

(* What [found] raises when the program is past what the machine holds (the
   stack or the heap ran out): kava's limit, never a refusal, as
   Kava_reader.Crashed is the reader's. *)
exception Crashed of string

(* The ownership rules judged on a reader's tree: what they found, or the
   first refusal. *)
val found : Reader_facts.t -> Resolve.resolved_program -> (Ownership_facts.found, Refusal.t) result
