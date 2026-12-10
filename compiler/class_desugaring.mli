(* Classes become plain functions as they are parsed (class_desugaring.ml,
   whose header says which); every class refusal's text lives there. *)

(* A class's constructor: the one written, or the default. *)
type constructor_kind = Default | Written of Ast.function_definition

(* A class's members: the constructor, and the methods and static methods,
   each with its name, and each `super.method` its methods call. *)
type class_body = { constructor : constructor_kind; methods : (string * Ast.function_definition) list; statics : (string * Ast.function_definition) list; supers : string list }

(* Every class refusal; class_refusal gives its text. *)
type class_refusal =
  | Two_classes_named of string
  | Extends_other
  | Never_ends
  | Two_constructors
  | Two_statics of string
  | Accessors
  | Fields
  | Private
  | Computed_names
  | Generators
  | Static_blocks
  | Named_by_literal
  | Returns_value
  | Super_missing
  | Nested_super
  | Super_method_in_constructor
  | Super_twice
  | This_before_super
  | Super_method_unknown of string
  | Super_in_static
  | Super_unexpected
  | This_in_static
  | This_outside
  | Assigns_class of string
  | Assigns_static
  | Instanceof_other

(* A class desugared: the class as the parser goes on to know it, and the
   declarators that replace it. *)
type class_desugared = { parsed_class : Parser_basics.parsed_class; declarators : Ast.declarator list }

(* The constructor's desugared name for a class's name. *)
val constructor_name : string -> string

(* Whether a name is a static method's desugared name. *)
val is_static_name : string -> bool

val class_refusal : class_refusal -> string

(* The refusal as a fault at the current token. *)
val class_refused : Parser_basics.state -> class_refusal -> ('a, Lexer.fault) result

(* Every class's name, in order, read from the tokens before the parse; a
   name declared twice is refused. *)
val declared_class_names : Lexer.token list -> (string list, Lexer.fault) result

(* A class's parent (`extends` a class declared above, or none) and the
   state after it. *)
val class_parent : Parser_basics.state -> (Parser_basics.parent * Parser_basics.state, Lexer.fault) result

(* A method's name, or the refusal of what stands where one should. *)
val method_key : Parser_basics.state -> (string, Lexer.fault) result

(* A written constructor's checks: it returns no value, and a derived
   class's calls `super(...)` as a statement of its own. *)
val constructor_checked :
  definition:Ast.function_definition -> made:Parser_basics.class_code -> refused_at:Parser_basics.state -> (unit, Lexer.fault) result

(* `super.method` in a method, and the state after it. *)
val super_method :
  Parser_basics.state -> code:Parser_basics.class_code -> parent:Parser_basics.parsed_class -> (Ast.expression * Parser_basics.state, Lexer.fault) result

(* `this`, and the state after it; refused outside a constructor or method. *)
val this_expression : Parser_basics.state -> (Ast.expression * Parser_basics.state, Lexer.fault) result

(* A class declaration as plain functions. *)
val class_desugared :
  name:string -> parent:Parser_basics.parent -> body:class_body -> position:Lexer.source_position -> class_desugared

(* A member read: a class's static method by its desugared name, any other
   as a member. *)
val member_read : Parser_basics.state -> receiver:Ast.expression -> key:string -> position:Lexer.source_position -> Ast.expression
