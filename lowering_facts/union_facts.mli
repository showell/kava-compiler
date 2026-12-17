(* The union rules of every lowering, one home: union_facts.ml's header
   says what each answers. *)

(* The type of every union record's `tag`: its variant's number, an i64. *)
val tag_shape : Kava_types.shape

(* A union's record: `tag` (tag_shape), then each payload field name once. *)
val record_fields : Kava_types.union -> (string * Kava_types.shape) list

(* The union a record's fields list lowers, if it is a union record. *)
val record_union : (string * Kava_types.shape) list -> Kava_types.union option

(* A variant's tag's number: its index among the union's tags. *)
val tag_number : Kava_types.union -> string -> int

(* A payload field name two variants give two types, if one does. *)
val slot_conflict : Kava_types.union -> string option

(* A union literal's parts as its record's (the tag's number, the written
   fields, 0 or false for the rest); any other record's as they are. *)
val literal_parts : (string * Kava_types.shape) list -> Ast.object_part list -> Ast.object_part list

(* A shape with every union in it written as its union record; one with
   none is itself, physically. *)
val lowered : Kava_types.shape -> Kava_types.shape

(* Whether an operator compares a tag a lowering compiles: === and !==. *)
val is_tag_compare : Ast.binary_operator -> bool

(* The union and written tag a tag comparison compares, if it is one: `===`
   or `!==` of a union's tag read and a written tag one of its variants
   has, so tag_number of its answer never fails. *)
val compared_tag :
  operator:Ast.binary_operator -> tag_union:(Ast.expression -> Kava_types.union option) -> Ast.expression -> Ast.expression -> (Kava_types.union * string) option

(* The receiver a lowering reads for [side], one operand of `left operator
   right`, when [side] is a union's tag read in a tag comparison; None for
   any other side. *)
val compared_tag_receiver :
  operator:Ast.binary_operator -> tag_union:(Ast.expression -> Kava_types.union option) -> Ast.expression -> Ast.expression -> Ast.expression -> Ast.expression option

(* What a lowering refuses, in its refusal's words, for a union's tag read
   anywhere but a tag comparison. *)
val tag_read_refusal : string
