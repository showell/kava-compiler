type t

val scanned : Tokens.t -> (t, Type_syntax.fault) result

val alias_name_at : Tokens.t -> Tokens.index -> string option

val is_declaration_start : t -> Tokens.index -> bool

val resolved : t -> Kava_types.shape -> Kava_types.shape
