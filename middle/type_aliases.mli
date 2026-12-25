type t

val scanned : Tokens.t -> (t, Written_shapes.fault) result

val alias_name_at : Tokens.t -> Tokens.index -> string option

val is_declaration_start : t -> Tokens.index -> bool

val shape : t -> Written_type.t -> (Kava_types.shape, Written_shapes.misnamed) result
