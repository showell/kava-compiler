(* Typing's checks before its walk: each type that names a class names one
   the program declares, each declared field's value is a literal of its
   type, and a subclass's member keeps its parent's types. Roc oracle:
   KavaTypingClasses (kava/roc/KavaTypingClasses.roc), reading the class
   table (Class_table, from F8) where the Roc decodes desugared names.

   The order is the Roc's, and the first refusal is reported: the types
   written (the typed names, then each signature's parameters and result,
   then the declared fields), then each field's value, then each field's
   override, then each class's methods' overrides, the classes in written
   order. *)

(* The program's classes, checked; or the first refusal, at Typing. *)
val checked_classes : Reader_facts.t -> Resolve.resolved_program -> (Class_table.t, Refusal.t) result

(* A method's signature as a refusal writes it, `` `get(x: i32): number` ``,
   or `untyped` for none (KavaTypingClasses.signature_text). *)
val signature_text : string -> Typing_shapes.function_types option -> string

(* The class names a type names, inside arrays, records and a Map's
   values (KavaTypingClasses.classes_named). *)
val classes_named : Kava_types.shape -> string list
