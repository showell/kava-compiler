type position = Lexer.source_position

type method_place = { method_name : string; position : position }

type class_facts = {
  class_name : string;
  parent_name : string option;
  fields : (string * Kava_types.shape) list;
  methods : method_place list;
  constructor_position : position;
  is_typed : bool;
}

type declared_field = { owner : string; field_name : string; shape : Kava_types.shape }

type t

val indexed : class_facts list -> t

val table :
  Ast.program -> Class_desugaring.class_table -> fields:declared_field list -> mentioned:string list -> signed:int list -> t

val classes_in_order : t -> class_facts list

val class_named : t -> string -> class_facts option

val field_type : t -> class_name:string -> string -> Kava_types.shape option

val inherited_method : t -> class_name:string -> string -> method_place option

val descends : t -> child:string -> ancestor:string -> bool

val has_typed_member : t -> string -> bool
