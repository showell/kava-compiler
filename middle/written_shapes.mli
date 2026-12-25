type reading = { shape : Kava_types.shape; next : Tokens.index }

type fault = { at : Tokens.index; why : string }

val shape : Written_type.t -> Kava_types.shape

val shape_at : Tokens.t -> Tokens.index -> (reading, fault) result

val alias_type_at : Tokens.t -> Tokens.index -> name:string -> (reading, fault) result
