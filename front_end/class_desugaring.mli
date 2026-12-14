(* Classes become plain functions as they are parsed (class_desugaring.ml,
   whose header says which). This module builds the desugared trees and
   names and holds every class refusal's text; it reads no parser state. *)

(* A class the parser has read: its name, its lineage (its name, then its
   ancestors', nearest first), its instances' methods and its static
   methods. *)
type parsed_class = { name : string; lineage : string list; methods : string list; statics : string list }

type parent = Base | Extends of parsed_class

(* The code of a class's member as it is parsed: the class's parent,
   whether `this` has been read and whether `super(...)` has been called
   (in a constructor), and each `super.method` called (in a method). *)
type class_code = { parent : parent; this_used : bool; super_called : bool; supers : string list }

(* A class's constructor: the one the class declares, or the default. *)
type constructor_kind = Default | Declared of Ast.function_definition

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

(* A class desugared: the class as the parser goes on to know it, the
   declarators that replace it, and the function number after those its
   new functions took (a default constructor's and the maker's). *)
type class_desugared = { parsed_class : parsed_class; declarators : Ast.declarator list; next_number : Ast.function_number }

(* The constructor's desugared name for a class's name. *)
val constructor_name : string -> string

(* Whether a name is a static method's desugared name. *)
val is_static_name : string -> bool

(* The desugared name of a class's static method: the class's name, then
   the method's. *)
val static_name : string -> string -> string

(* The refusal's fault text. *)
val class_refusal : class_refusal -> string

(* Every class's name, in order, read from the tokens before the parse; a
   name declared twice is refused. *)
val declared_class_names : Lexer.token list -> (string list, Lexer.fault) result

(* A written constructor's refusal, if it has one: it must return no value,
   and a derived class's must call `super(...)` as a statement of its own. *)
val constructor_refusal : definition:Ast.function_definition -> made:class_code -> class_refusal option

(* `super.method`, in a method of a class whose parent is named
   [parent_name], as the tree reads it: `this` at the method's super key. *)
val super_member : parent_name:string -> method_name:string -> position:Lexer.source_position -> span:Ast.span -> Ast.expression

(* A class declaration as plain functions. *)
val class_desugared : name:string -> parent:parent -> body:class_body -> position:Lexer.source_position -> span:Ast.span -> next_number:Ast.function_number -> class_desugared
