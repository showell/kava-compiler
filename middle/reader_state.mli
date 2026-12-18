type t

type returned = Valued | Bare
type ending = Written_semicolon of { end_offset : int } | Inserted_semicolon of { end_offset : int }
type return_site = { keyword : Tokens.index; returned : returned; ending : ending; next_token : Tokens.index }

type building = {
  strip_cuts : Edits.span list;
  checked_edits : Edits.edit list;
  body_wraps : Reader_facts.body_wrap list;
  uses : Reader_facts.use list;
  results_named : Reader_facts.use list;
  constants : Tokens.index list;
  ghost_names : string list;
  ghost_fields : string list;
  loops : Reader_facts.stretch list;
  bodies : Reader_facts.stretch list;
  loop_bodies : Reader_facts.loop_body list;
  sites : Reader_facts.charged_site list;
  cost_claims : Reader_facts.costed list;
  loop_claim_words : Tokens.index list;
  sized_functions : string list;
  declared_functions : Reader_facts.declared_function list;
  bodies_typed : Reader_facts.typed_body list;
  edge_guards : Reader_facts.edge_guarded list;
  owned_declared : Reader_facts.owned_declaration list;
  parameter_holds : Reader_facts.parameter_holds list;
  argument_holds : Reader_facts.argument_hold list;
  owned_results : int list;
  drafted : Reader_facts.draft list;
  contracted_functions : Reader_facts.contracted list;
  typed_names : Reader_facts.typed_name list;
  typed_makes : Reader_facts.typed_make list;
  signatures : Reader_facts.signature list;
  typed_parameters : Reader_facts.typed_parameter list;
  typed_fields : Reader_facts.typed_field list;
  tree_cuts : Reader_facts.tree_cut list;
  expects : Reader_facts.expected list;
}

val create : file:string -> text:string -> Tokens.t -> Type_aliases.t -> t

val file : t -> string
val text : t -> string
val tokens : t -> Tokens.t
val aliases : t -> Type_aliases.t

val at : t -> Tokens.index
val set_place : t -> Tokens.index -> unit

val advance : t -> unit

val token_at : t -> Tokens.index -> Lexer.token
val token : t -> Lexer.token
val next_token : t -> Lexer.token
val previous_token : t -> Lexer.token

val is_punct : t -> string -> bool
val is_word : t -> string -> bool

val is_closer : Lexer.token_kind -> bool

val is_next_on_line : t -> bool

val refuse : t -> string -> 'a
val refuse_at : t -> Tokens.index -> string -> 'a

val expect_punct : t -> string -> unit

val spelling : t -> Tokens.index -> string

val one_line : t -> Reader_facts.stretch -> string

val code : t -> Reader_facts.code

val with_code : t -> Reader_facts.code -> (unit -> 'a) -> 'a

val building : t -> building
val record : t -> (building -> building) -> unit

val added_since : 'a list -> mark:'a list -> 'a list

val add_edits : t -> strip_cuts:Edits.span list -> checked_edits:Edits.edit list -> unit

val delete_in_both : t -> Reader_facts.stretch -> unit

val delete_ghost : t -> Tokens.index -> unit

val add_use : t -> index:Tokens.index -> name:string -> role:Reader_facts.role -> unit

val add_loop_body : t -> code:Reader_facts.code -> Reader_facts.loop_body -> unit

val open_frame : t -> unit
val add_return : t -> return_site -> unit
val is_in_function : t -> bool
val close_frame : t -> return_site list

val olds_count : t -> int
val set_olds_count : t -> int -> unit

val speculating : t -> (unit -> 'a) -> ('a, Refusal.t) result

val read_whole : t -> (unit -> unit) -> (Reader_facts.t, Refusal.t) result
