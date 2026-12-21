module String_set : Set.S with type elt = string

type parsed_class = { name : string; lineage : string list; methods : String_set.t; statics : string list }

type parent = Base | Extends of parsed_class

type class_code = { parent : parent; this_used : bool; super_called : bool; supers : string list }

type constructor_kind = Default | Declared of Ast.js_function_definition

type class_body = { constructor : constructor_kind; methods : (string * Ast.js_function_definition) list; statics : (string * Ast.js_function_definition) list; supers : string list }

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

type class_method = { method_name : string; method_number : Ast.function_number; is_static : bool }

type class_entry = {
  class_name : string;
  parent_name : string option;
  own_methods : class_method list;
  constructor_number : Ast.function_number;
  maker_number : Ast.function_number;
  declarator_positions : Lexer.source_position list;
}

module Offset_map : Map.S with type key = int

type class_table = class_entry Offset_map.t

val empty_class_table : class_table

val class_added : class_table -> keyword:Lexer.source_position -> class_entry -> class_table

type class_desugared = { parsed_class : parsed_class; entry : class_entry; declarators : Ast.js_declarator list; next_number : Ast.function_number }

val constructor_name : string -> string

val super_method : string -> string option

val constructed_class : string -> string option

val is_static_name : string -> bool

val static_name : string -> string -> string

val class_refusal : class_refusal -> string

val declared_class_names : Lexer.token list -> (string list, Lexer.fault) result

val constructor_refusal : definition:Ast.js_function_definition -> made:class_code -> class_refusal option

val super_member : parent_name:string -> method_name:string -> position:Lexer.source_position -> span:Ast.span -> Ast.js_expression

val class_desugared : name:string -> parent:parent -> body:class_body -> position:Lexer.source_position -> span:Ast.span -> next_number:Ast.function_number -> class_desugared
