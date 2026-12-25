val tag_shape : Kava_types.shape

val record_fields : Kava_types.union -> (string * Kava_types.shape) list

val record_union : (string * Kava_types.shape) list -> Kava_types.union option

val tag_number : Kava_types.union -> string -> int

val slot_conflict : Kava_types.union -> string option

val literal_parts : (string * Kava_types.shape) list -> Ast.object_part list -> Ast.object_part list

val lowered : Kava_types.shape -> Kava_types.shape

val is_tag_compare : Operators.binary_operator -> bool

val compared_tag :
  operator:Operators.binary_operator -> tag_union:(Ast.expression -> Kava_types.union option) -> Ast.expression -> Ast.expression -> (Kava_types.union * string) option

val compared_tag_receiver :
  operator:Operators.binary_operator -> tag_union:(Ast.expression -> Kava_types.union option) -> Ast.expression -> Ast.expression -> Ast.expression -> Ast.expression option

val tag_read_refusal : string
