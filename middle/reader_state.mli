(* The reader's working state, one per program: where it is in the tokens,
   which code it reads, the returns of each function being read, and the
   facts gathered so far; and the small readings over tokens every part of
   the reader shares. Roc oracle: KavaState, its working half
   (kava/roc/KavaState.roc).

   The state is mutable and threaded once through the reader. A refusal is
   raised by [refuse] or [refuse_at] alone and caught by [read_whole], the
   reader's entry, or by [speculating]: the Roc's first fault wins, with no
   recovery, so no reading function returns a result. *)

type t

(* A function's `return`: its keyword's token, whether it gives a value, how
   its statement ends (its own `;`, or one JavaScript inserts, and the byte
   past its last token), and
   the token after it. *)
type returned = Valued | Bare
type ending = Written_semicolon of { end_offset : int } | Inserted_semicolon of { end_offset : int }
type return_site = { keyword : Tokens.index; returned : returned; ending : ending; next_token : Tokens.index }

(* The facts gathered so far. EVERY LIST IS NEWEST FIRST, so an append is a
   cons and a saved list is a mark: the items added since a mark are the
   ones before it ([added_since]). [facts] turns them to the Roc's order.
   [results_named] is working state: the uses named `result`, apart, for
   KavaReaderFunctions.result_kept_apart. *)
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

(* A program's state at its first token, its aliases scanned. *)
val create : file:string -> text:string -> Tokens.t -> Type_aliases.t -> t

val file : t -> string
val text : t -> string
val tokens : t -> Tokens.t
val aliases : t -> Type_aliases.t

(* ---- the place ---- *)

val at : t -> Tokens.index
val set_place : t -> Tokens.index -> unit

(* One token on; End stays where it is. *)
val advance : t -> unit

(* The token at [index] (End at or past the end), here, after here, and
   before here (the first token at the start). *)
val token_at : t -> Tokens.index -> Lexer.token
val token : t -> Lexer.token
val next_token : t -> Lexer.token
val previous_token : t -> Lexer.token

val is_punct : t -> string -> bool
val is_word : t -> string -> bool

(* Whether a token closes something: `)`, `]`, `}`, End, a template's
   middle or tail. *)
val is_closer : Lexer.token_kind -> bool

(* Whether the next token is on the line of this one, and is not End. *)
val is_next_on_line : t -> bool

(* ---- refusals ---- *)

(* Refuse the program at the token here, or at [index] (End at or past the
   end). Neither returns. *)
val refuse : t -> string -> 'a
val refuse_at : t -> Tokens.index -> string -> 'a

(* Past the punctuation [text] here, or a refusal naming what is here. *)
val expect_punct : t -> string -> unit

(* ---- text ---- *)

(* A token as a message names it: `the end of the program`, or its text in
   backticks. *)
val spelling : t -> Tokens.index -> string

(* The tokens of [stretch] on one line: each token's text, one space where
   the source had space or a line between two. *)
val one_line : t -> Reader_facts.stretch -> string

(* ---- the code ---- *)

val code : t -> Reader_facts.code

(* [read ()] in [code]'s code, the code before restored however it ends. *)
val with_code : t -> Reader_facts.code -> (unit -> 'a) -> 'a

(* ---- recording ---- *)

(* The gathered facts, and a change to them. *)
val building : t -> building
val record : t -> (building -> building) -> unit

(* The items of [current] added since [mark] (an earlier value of the same
   list, which [current] ends with), in the order added. *)
val added_since : 'a list -> mark:'a list -> 'a list

(* Each mode's edits, in the order given, filtered by the code: ordinary
   code's go to both modes, a ghost's to checked mode alone (its own
   deletion covers strip mode), and a clause's to neither (its text is
   deleted and written again whole). The one home of that rule. *)
val add_edits : t -> strip_cuts:Edits.span list -> checked_edits:Edits.edit list -> unit

(* The tokens of [stretch] deleted in both modes, with the spaces before. *)
val delete_in_both : t -> Reader_facts.stretch -> unit

(* The ghost from its keyword's token to the token before here deleted
   whole in strip mode, and its `ghost` word alone in a checked build. *)
val delete_ghost : t -> Tokens.index -> unit

(* A name met at [index], in the code here. *)
val add_use : t -> index:Tokens.index -> name:string -> role:Reader_facts.role -> unit

(* A loop's body read in [code]'s code: counted mode counts ordinary code's
   alone. *)
val add_loop_body : t -> code:Reader_facts.code -> Reader_facts.loop_body -> unit

(* ---- functions being read ---- *)

(* A function's frame opened; a `return` recorded in the innermost; whether
   any is open; and the innermost closed, its returns in the order read. *)
val open_frame : t -> unit
val add_return : t -> return_site -> unit
val is_in_function : t -> bool
val close_frame : t -> return_site list

(* How many `old(x)` locals the checks have numbered so far. *)
val olds_count : t -> int
val set_olds_count : t -> int -> unit

(* ---- control ---- *)

(* [read ()], then the state put back as it was before, whether it read or
   refused: the one speculative read (KavaReaderGrammar's old_size). *)
val speculating : t -> (unit -> 'a) -> ('a, Refusal.t) result

(* [read ()] over the whole program, then its facts; or its refusal. The
   reader's entry, the one other place a refusal is caught. *)
val read_whole : t -> (unit -> unit) -> (Reader_facts.t, Refusal.t) result
