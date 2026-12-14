(* A KavaScript program read as the compiler reads it, step by step: the one
   home of the steps' order. Roc oracle: KavaProgram.found_of
   (kava/roc/KavaProgram.roc:93-132), every mode's (`EnforcedOnly`: the
   claims are judged). The steps after the ownership rules are later
   units'. *)

(* A program read up to and including the ownership rules. *)
type owned = { reader : Reader_facts.t; tree : Resolve.resolved_program; bindings : Bindings_facts.t; found : Ownership_facts.found }

(* The program [text] from [file] read through found_of's steps, in its
   order: the tokens and the reader, the claims, the ghosts, the tree, the
   expects, the defaults, `Math`, the searches, the builtins, and the
   ownership rules' found; or the first refusal, named by its step. *)
val owned : file:string -> string -> (owned, Refusal.t) result
