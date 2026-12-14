(* The parser's state and its small steps (parser_basics.ml). Parser opens
   this module and builds new states with `{ state with ... }`, so the
   state's record stays concrete, the bracket table (close_indices)
   included; what is hidden is how that table is built, the token lookup
   by index, and the reserved words' list. *)

module String_set : Set.S with type elt = string

module String_map : Map.S with type key = string

(* What encloses the parse: a loop, a switch, or a label on a loop or on
   anything else. *)
type enclosure = Looping | Switching | Loop_label of string | Block_label of string

(* What `this` and `super` mean where the parser is: outside any class
   member, or in a class's constructor, method or static method; the class
   types are Class_desugaring's. *)
type receiver = Outside_class_members | Constructing of Class_desugaring.class_code | In_method of Class_desugaring.class_code | In_static

(* The parser's state (parser_basics.ml says each field): the tokens, the
   bracket table, the current token's index, the function count (which
   sets captures, counting as the Roc does), the next function number, the
   enclosures, every class's name, the classes parsed so far and in scope,
   the names of every class parsed so far, every parsed class's class
   table entry (F8), the receiver, and the nesting depth. *)
type state = {
  tokens : Lexer.token array;
  close_indices : int array;
  token_index : int;
  functions : int;
  next_number : Ast.function_number;
  enclosing : enclosure list;
  class_names : String_set.t;
  classes : Class_desugaring.parsed_class String_map.t;
  parsed_class_names : String_set.t;
  class_table : Class_desugaring.class_table;
  receiver : receiver;
  depth : int;
}

(* How deep statements and expressions may nest; past it the parser
   refuses the program rather than overflow the stack. *)
val nesting_limit : int

(* The state at the first token; tokens that don't end with End raise
   invalid_arg. *)
val start : Lexer.token list -> class_names:string list -> state

(* Whether a name is a class's name, declared anywhere in the program. *)
val is_class_name : state -> string -> bool

(* The class of a name, when one is parsed already. *)
val parsed_class_named : state -> string -> Class_desugaring.parsed_class option

(* The state with an enclosure added inside the ones in force. *)
val state_inside : state -> enclosure -> state

(* The state after a construct ([inner]) with the enclosures of the state
   before it ([outer]) again. *)
val state_outside : inner:state -> outer:state -> state

(* The labels in force, outermost first. *)
val label_names : enclosure list -> string list

(* A label's number: the place of its innermost use among the labels in
   force. *)
val label_number : enclosure list -> string -> int

val current_token : state -> Lexer.token

(* The token after the current one; at the end, the end token again. *)
val next_token : state -> Lexer.token

val is_end : state -> bool

(* The state at the next token; at the end, the same state. *)
val next_state : state -> state

val is_punct : state -> string -> bool

val is_word : state -> string -> bool

val current_position : state -> Lexer.source_position

(* The offset past the last token consumed: the token before the current
   one's end_offset, or 0 at the first token (docs/MIDDLE_TYPES.md, F6). *)
val consumed_end : state -> int

(* A fault at the current token. *)
val fault_here : state -> string -> Lexer.fault

(* A fault at a position. *)
val fault_at : Lexer.source_position -> string -> Lexer.fault

(* A token's kind as a fault text names it. *)
val token_text : Lexer.token_kind -> string

(* The state past the punctuator, or a fault naming what stands there. *)
val expect_punct : state -> string -> (state, Lexer.fault) result

(* A statement's end: a `;` (taken), or a `}`, the end, or a line break
   (left). *)
val end_of_statement : state -> (state, Lexer.fault) result

(* The fault text of a class's name declared again. *)
val class_redeclared : string -> string

val is_reserved : string -> bool

(* A name and the state after it, the text saying what it names; a
   reserved word or a class's name is refused. *)
val name_here : state -> string -> (string * state, Lexer.fault) result

(* Why a word outside the subset is refused, if it is one. *)
val unsupported_word : string -> string option

(* The current token's refusal, if it is an unsupported word. *)
val refuse_unsupported_word : state -> (unit, Lexer.fault) result

(* Whether a function was made since the given function count. *)
val capture_since : state -> int -> bool

(* A loop's start: `for`, `while` or `do`, after any labels. *)
val is_loop_start : state -> bool

(* After a list's part: a `,` (taken) or the closing punctuator (left). *)
val after_part : state -> string -> string -> (state, Lexer.fault) result

(* The index of the bracket that closes the opening bracket at the current
   token, or of the end token when none does; invalid_arg when the current
   token opens no bracket. *)
val matching_close : state -> int

val is_pattern_assignment : state -> bool

(* The state after a binding: past a bracketed pattern's close (never past
   the end token), or past one name. *)
val after_binding : state -> state

val is_arrow_start : state -> bool

(* A fault when the current token is one of the punctuators, the text
   given and the punctuator after it. *)
val refuse_operator : state -> string list -> string -> (unit, Lexer.fault) result

(* A shared property refusal as a fault at the current token. *)
val refusal_here : state -> Shared_refusal.t -> ('a, Lexer.fault) result

(* A property's name after `.`, and the state after it. *)
val property_name : state -> (string * state, Lexer.fault) result
