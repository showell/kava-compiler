type member = Plain_function | Class_constructor | Class_method

type placing = {
  member : member;
  kind : Reader_facts.function_kind;
  invariants : Check_texts.clause list;
  name : string option;
  site : Tokens.index;
}

type costing = {
  contract : Check_texts.contract;
  kind : Reader_facts.function_kind;
  binding_name : string option;
  name : string option;
  claims : Reader_facts.claim list;
  proves_result : bool;
}

val binding_name : Reader_state.t -> placing -> string option

val add_holds : Reader_state.t -> site:Tokens.index -> Check_texts.parameter list -> unit

val code_with_olds : Reader_state.t -> Reader_facts.stretch -> string * Check_texts.old list

val add_contracted :
  Reader_state.t -> site:Tokens.index -> name:string option -> Check_texts.parameter list -> Reader_facts.proved_clause list -> unit

val check_result_kept_apart : Reader_state.t -> results_mark:Reader_facts.use list -> Reader_facts.stretch -> unit

val costed_claims : costing -> Reader_facts.body_bytes -> Reader_facts.costed list

val close_body :
  Reader_state.t -> stretch:Reader_facts.stretch -> Check_texts.contract -> Reader_facts.costed list -> Reader_state.return_site list

val close_block_body :
  Reader_state.t ->
  costing ->
  open_offset:int ->
  close_offset:int ->
  stretch:Reader_facts.stretch ->
  results_mark:Reader_facts.use list ->
  unit
