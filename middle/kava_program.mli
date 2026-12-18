(* A KavaScript program read as the compiler reads it, step by step: the one
   home of the steps' order. Roc oracle: KavaProgram.found_of and
   read_steps (kava/roc/KavaProgram.roc), every mode's (`EnforcedOnly`: the
   claims are judged), the claims left to be measured, as the `kava-proved
   1` printer reads them (U6 writes the static cost check). The contracts
   (U7) come next; [read] is U8's record. *)

(* A program read up to and including the ownership rules: the bindings
   and each method receiver's kind, which the rules after them read again,
   and the search calls, which the output writes; and what each top-level
   function names and writes of the top-level variables (Global_uses, made
   once here), which the ownership rules and the backends read. *)
type owned = {
  reader : Reader_facts.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  searches : Lexer.source_position list;
  uses : Global_uses.t;
  found : Ownership_facts.found;
}

(* The program [text] from [file] read through found_of's steps, in its
   order: the tokens and the reader, the claims, the ghosts, the tree, the
   expects, the defaults, `Math`, the searches, the builtins, and the
   ownership rules' found; or the first refusal, named by its step. *)
val owned : file:string -> string -> (owned, Refusal.t) result

(* A program read through the static rules after the ownership rules, up
   to the type rules, and whether the type rules judge it (Judged). *)
type ruled = { owned : owned; is_judged : bool }

(* [owned]'s steps, then read_steps' after them up to the type rules, in
   its order: the handovers, the block functions, the early calls, and the
   additions enforced (Rules_on_reader.enforced_only); or the first
   refusal, named by its step. *)
val ruled : file:string -> string -> (ruled, Refusal.t) result

(* The arity step, read_steps' last rule: it comes after the type rules and
   the contracts, which [ruled] doesn't run yet, so its caller runs it
   after them. A judged program's calls are typing's, so this passes it;
   any other is held to Rules_on_bindings.arity_held. *)
val arity_reported : ruled -> (unit, Refusal.t) result

(* A program read through the type rules: what they proved. *)
type typed = { ruled : ruled; proved : Typing.proved }

(* [ruled]'s steps, then the type rules (Typing.proved_program), then the arity
   step; the contracts (U7) will come between the last two. *)
val typed : file:string -> string -> (typed, Refusal.t) result

(* A program read through every step: what a backend walks. The static
   cost check (U6) and the contracts (U7) are later layers, not run yet.
   [compilers_tree] is the tree the compilers read (docs/ARCHITECTURE.md, one parse):
   the typed tree with its top-level expects dropped, every node left as it
   was, so its places, bindings and function numbers are the typed
   tables'. [program_traps] and [expect_traps] split [typed.proved.traps],
   in its order, by whether the trap's position is inside an expect's span. *)
type read = { typed : typed; compilers_tree : Ast.program; program_traps : Trap.t list; expect_traps : Trap.t list }

(* [typed]'s steps, then the compilers' tree and the traps' split; or the
   first refusal, named by its step. *)
val read : file:string -> string -> (read, Refusal.t) result
