(* Narrowing a union by its tag (LANGUAGE.md, "Tagged unions"): the one
   home of what a test proves about a name of a union type, and of which
   names may be narrowed. Only a NAME is narrowed (a local or a parameter),
   never a field path: a union can't change, so only an assignment of the
   name changes what it holds. The typing walk applies the proofs and the
   kills; nothing else narrows.

   A fact is a name's tags, the variants it may hold; a name with no fact
   may hold any. `u.tag === "A"` proves {u: [A]} when true and u's other
   tags when false (`!==` the other way round); `!t` swaps; `t && u` and
   `t || u` combine their sides' proofs, the right side read under what
   the left proves. A name some function assigns without declaring it
   (closure_written) is never narrowed: a call could change it between a
   test and a read. *)

module B = Typing_state.Bindings

type facts = string list B.t

type proof = { when_true : facts; when_false : facts }

(* What [test] proves, read against the facts in force (state.narrowed). *)
val proves : Typing_state.t -> Ast.expression -> proof

(* [facts] with [extra]'s added, each name's tags the two sets' common
   ones: the facts on a path a test's proof holds on. *)
val refined : facts -> facts -> facts

(* The facts that hold after two paths meet: a name narrowed on both, to
   either set's tags; a name narrowed on one only, not at all. *)
val joined : facts -> facts -> facts

(* [facts] with the name's fact dropped: it was given a value. *)
val killed : facts -> Binding.t -> facts

(* The names statements, or an expression, assign or declare (patterns
   included, nested functions' too): a loop's kills. *)
val assigned : Ast.statement list -> Binding.t list
val assigned_in_expression : Ast.expression -> Binding.t list

(* The names some function assigns without declaring them. *)
val closure_written : Ast.statement list -> (Binding.t, unit) Hashtbl.t

(* The union a name holds, as typing proved it. *)
val held_union : Typing_state.t -> Binding.t -> Kava_types.union option

(* The tags a name of [union] may hold here: its fact's, or every tag. *)
val tags_now : Typing_state.t -> Binding.t -> Kava_types.union -> string list

(* Whether a name may be narrowed: no function assigns it from outside. *)
val is_narrowable : Typing_state.t -> Binding.t -> bool
