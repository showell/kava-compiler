(* Types as a program writes them: an annotation, deleted in both modes and
   kept for the typing pass; a function's result type, and the refusal of a
   typed function that says none; and the signature the typing pass reads.
   Roc oracle: KavaReaderAnnotations (kava/roc/KavaReaderAnnotations.roc). *)

(* The type after the `:` here, its aliases resolved, deleted in both modes,
   the reader past it. A type the typing pass proves ([is_proved]: on a
   named parameter, a result, or a named `let` or `const`) in ordinary code
   is a fact for it; any other is drafted. *)
val annotation : Reader_state.t -> is_proved:bool -> Check_texts.typed

(* At the `Map` or `Set` of `new Map<K, V>(...)`: its type argument read
   as the type it is made as, deleted in both modes, and a fact for the
   typing pass in ordinary code (drafted in any other); the reader past it.
   A class named [made] takes none: refused at its `<`. *)
val made_type : Reader_state.t -> made:string -> unit

(* The refusal of a type argument on `new` for a class. *)
val class_type_argument_refusal : string -> string

(* A function's parameters and result recorded for the typing pass when any
   has a type, by the token its function starts at. *)
val add_signature : Reader_state.t -> site:Tokens.index -> parameters:Check_texts.parameter list -> result:Check_texts.result_type -> unit

(* A function's result type, after its parameters, when it has one. *)
val result_type : Reader_state.t -> Check_texts.result_type

(* A refusal when a function with a typed parameter says no result type
   (a constructor gives its instance). *)
val check_result_said :
  Reader_state.t ->
  site:Tokens.index ->
  name:string option ->
  parameters:Check_texts.parameter list ->
  result:Check_texts.result_type ->
  is_constructor:bool ->
  unit
