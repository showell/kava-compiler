val annotation : Reader_state.t -> is_proved:bool -> Check_texts.typed

val made_type : Reader_state.t -> made:string -> unit

val class_type_argument_refusal : string -> string

val add_signature : Reader_state.t -> site:Tokens.index -> parameters:Check_texts.parameter list -> result:Check_texts.result_type -> unit

val result_type : Reader_state.t -> Check_texts.result_type

val check_result_said :
  Reader_state.t ->
  site:Tokens.index ->
  name:string option ->
  parameters:Check_texts.parameter list ->
  result:Check_texts.result_type ->
  is_constructor:bool ->
  unit
