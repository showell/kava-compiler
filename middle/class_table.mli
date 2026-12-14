(* What typing knows of a program's classes: each class's parent, its
   declared fields, its methods and its constructor, and whether it is
   typed. Roc oracle: KavaClasses (kava/roc/KavaClasses.roc).

   The Roc rebuilds the classes by decoding the names class desugaring
   writes (`#methods C`, `#construct C`, `#extends C`). Here the desugaring's
   class table (F8, Class_desugaring.class_table) names each class, its
   parent, its methods' and its constructor's function numbers; the tree
   gives each number's position. No `#` name is read.

   As the Roc's, only the classes declared at the program's top level are
   known (KavaClasses.classes_of reads `tree.statements`), in the order
   they are written.

   A CLASS IS TYPED when a type names it, it declares a field, or one of
   its methods or its constructor has a typed parameter or result; and so
   is every class it extends or that extends it, transitively. *)

type position = Lexer.source_position

(* An instance method the class writes itself: its name and its function's
   position. *)
type method_place = { method_name : string; position : position }

(* A class: its name, its parent's, its own declared fields in declared
   order, its own instance methods in written order, its constructor's
   position (the written constructor's, or the class keyword's, Desugared,
   for the default), and whether it is typed. *)
type class_facts = {
  class_name : string;
  parent_name : string option;
  fields : (string * Kava_types.shape) list;
  methods : method_place list;
  constructor_position : position;
  is_typed : bool;
}

(* A declared field, by its class's name. *)
type declared_field = { owner : string; field_name : string; shape : Kava_types.shape }

type t

(* The classes indexed as given, each class's members flattened once
   (KavaClasses.classes_by_name). *)
val indexed : class_facts list -> t

(* The program's classes from its top-level statements and the
   desugaring's table, each typed or not: [mentioned] holds each class a
   type names, [signed] the Written offset of each function with a typed
   parameter or result (KavaClasses.classes_of). *)
val table :
  Ast.program -> Class_desugaring.class_table -> fields:declared_field list -> mentioned:string list -> signed:int list -> t

(* The classes, in the order they are written. *)
val classes_in_order : t -> class_facts list

(* The class of that name, if the program declares it at its top level. *)
val class_named : t -> string -> class_facts option

(* A field's type, the class's own or its parents', nearest first. *)
val field_type : t -> class_name:string -> string -> Kava_types.shape option

(* A method, the class's own or its parents', nearest first. *)
val inherited_method : t -> class_name:string -> string -> method_place option

(* Whether [child] is [ancestor] or extends it. *)
val descends : t -> child:string -> ancestor:string -> bool

(* Whether any typed class declares a field, or has a method, of the name. *)
val has_typed_member : t -> string -> bool
