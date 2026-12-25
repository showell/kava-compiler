val annotation : Reader_state.t -> is_proved:bool -> Reader_facts.typed

val member_annotation : Reader_state.t -> is_proved:bool -> Reader_facts.typed

val made_type : Reader_state.t -> made:string -> unit

val class_type_argument_refusal : string -> string

val add_signature : Reader_state.t -> site:Tokens.index -> parameters:Reader_facts.parameter list -> result:Reader_facts.result_type -> unit

val result_type : Reader_state.t -> Reader_facts.result_type

val check_result_said :
  Reader_state.t ->
  site:Tokens.index ->
  name:string option ->
  parameters:Reader_facts.parameter list ->
  result:Reader_facts.result_type ->
  is_constructor:bool ->
  unit
