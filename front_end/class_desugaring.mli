(* Classes become plain functions as they are parsed (class_desugaring.ml,
   whose header says which). This module builds the desugared trees and
   names and holds every class refusal's text; it reads no parser state. *)

module String_set : Set.S with type elt = string

(* A class the parser has read: its name, its lineage (its name, then its
   ancestors', nearest first), its instances' methods (a set, shared with
   its parent's) and its static methods. *)
type parsed_class = { name : string; lineage : string list; methods : String_set.t; statics : string list }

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
  | Extends_out_of_scope of string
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

(* The class table (docs/MIDDLE_TYPES.md, F8): what the desugaring knows
   of each class, handed on beside the tree, so no later pass decodes a
   desugared name. A method the class writes itself: its name, its
   function's number, and whether it is static. *)
type class_method = { method_name : string; method_number : Ast.function_number; is_static : bool }

(* A class's entry: its name, its parent's, its own methods (the instance
   methods in written order, then the static ones), its constructor's
   function number (the written one, or the default's), its maker's (the
   function named for the class, which makes an instance), and the
   positions of the declarators that replace it, in order, each Desugared
   at the class keyword. *)
type class_entry = {
  class_name : string;
  parent_name : string option;
  own_methods : class_method list;
  constructor_number : Ast.function_number;
  maker_number : Ast.function_number;
  declarator_positions : Lexer.source_position list;
}

module Offset_map : Map.S with type key = int

(* Every class of a program, by its `class` keyword's Written offset (C1). *)
type class_table = class_entry Offset_map.t

(* The table of a program with no class. *)
val empty_class_table : class_table

(* The table with one more class, whose keyword is at the position given;
   a Desugared keyword, or a second class at one offset, is refused
   (Invalid_argument: a broken invariant). *)
val class_added : class_table -> keyword:Lexer.source_position -> class_entry -> class_table

(* A class desugared: the class as the parser goes on to know it, its
   class table entry, the declarators that replace it, and the function
   number after those its new functions took (a default constructor's and
   the maker's). *)
type class_desugared = { parsed_class : parsed_class; entry : class_entry; declarators : Ast.declarator list; next_number : Ast.function_number }

(* The constructor's desugared name for a class's name. *)
val constructor_name : string -> string

(* The method a desugared `super.m`'s key names (the key a class's methods
   table holds its parent's `m` under), or None for any other key: a
   message spells it as written, `super.m`. *)
val super_method : string -> string option

(* The class whose constructor [name] is ([constructor_name]'s), or None. *)
val constructed_class : string -> string option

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
