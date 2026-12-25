type member = Plain_function | Class_constructor | Class_method

type placing = { member : member; kind : Reader_facts.function_kind; name : string option; site : Tokens.index }

type costing = {
  parameters : Reader_facts.parameter list;
  result : Reader_facts.result_type;
  kind : Reader_facts.function_kind;
  binding_name : string option;
  name : string option;
  claims : Reader_facts.claim list;
}

val binding_name : Reader_state.t -> placing -> string option

val add_holds : Reader_state.t -> site:Tokens.index -> Reader_facts.parameter list -> unit

val add_contracted :
  Reader_state.t -> site:Tokens.index -> name:string option -> Reader_facts.parameter list -> Reader_facts.proved_clause list -> unit

val check_result_unnamed : Reader_state.t -> unit

val costed_claims : costing -> Reader_facts.body_bytes -> Reader_facts.costed list

val close_body : Reader_state.t -> stretch:Reader_facts.stretch -> result:Reader_facts.result_type -> Reader_facts.costed list -> unit

val close_block_body : Reader_state.t -> costing -> open_offset:int -> close_offset:int -> stretch:Reader_facts.stretch -> unit
