(* What a function's reading carries (where it stands, its contract, its
   costing) and the facts the reader hands on from it: its parameters'
   holds, the clauses KavaContracts proves, the `old(x)` locals its checks
   save, its body's checks, and the refusal of a variable named `result`
   where checks name the value returned so. Roc oracle: KavaReaderFunctions
   (kava/roc/KavaReaderFunctions.roc). *)

(* What a function is, for its checks: a plain function, a class's
   constructor, or a method its class's invariants hold after. *)
type member = Plain_function | Class_constructor | Class_method

(* Where a function stands: what its checks hold it to, its kind, its
   class's invariants, its name, and the token it starts at as the parser
   places it (`function`, a method's key, an arrow's first token). *)
type placing = {
  member : member;
  kind : Reader_facts.function_kind;
  invariants : Check_texts.clause list;
  name : string option;
  site : Tokens.index;
}

(* A function's contract, kind, names and cost claims, and whether an
   `ensures` KavaContracts proves names `result`. *)
type costing = {
  contract : Check_texts.contract;
  kind : Reader_facts.function_kind;
  binding_name : string option;
  name : string option;
  claims : Reader_facts.claim list;
  proves_result : bool;
}

(* The name an unnamed `function` expression is given by its declaration
   (`const f = function (...)`), read from the two tokens before it. *)
val binding_name : Reader_state.t -> placing -> string option

(* A function's parameters' holds recorded when any is held. *)
val add_holds : Reader_state.t -> site:Tokens.index -> Check_texts.parameter list -> unit

(* The clause tokens [stretch] as a check runs them, each `old(x)` the local
   that saves `x` at entry, numbered on from the state's count, which this
   moves past them: the code, and the locals. *)
val code_with_olds : Reader_state.t -> Reader_facts.stretch -> string * Check_texts.old list

(* A function's proved clauses recorded when it has any. *)
val add_contracted :
  Reader_state.t -> site:Tokens.index -> name:string option -> Check_texts.parameter list -> Reader_facts.proved_clause list -> unit

(* A refusal when ordinary code in [stretch] names `result` as a variable;
   the uses named `result` since [results_mark] are the candidates. *)
val check_result_kept_apart : Reader_state.t -> results_mark:Reader_facts.use list -> Reader_facts.stretch -> unit

(* A function's cost claims, for counted mode, its body [body]. *)
val costed_claims : costing -> Reader_facts.body_bytes -> Reader_facts.costed list

(* Past a function's body, its tokens [stretch]: its frame closed (its
   returns given back), the body recorded with whether it is typed, and its
   cost claims. *)
val close_body :
  Reader_state.t -> stretch:Reader_facts.stretch -> Check_texts.contract -> Reader_facts.costed list -> Reader_state.return_site list

(* Past a block body's `}`: the body closed ([open_offset] the byte after its
   `{`, [close_offset] its `}`'s start), a declared function's name and edge
   guards recorded, then its checks at its entry and at each way out. *)
val close_block_body :
  Reader_state.t ->
  costing ->
  open_offset:int ->
  close_offset:int ->
  stretch:Reader_facts.stretch ->
  results_mark:Reader_facts.use list ->
  unit
