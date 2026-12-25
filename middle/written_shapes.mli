type reading = { written : Written_type.t; next : Tokens.index }

type alias_reading = { body : Written_type.alias_body; next : Tokens.index }

type fault = { at : Tokens.index; why : string }

type misnamed = { position : Source_position.t; why : string }

val shape : named:(string -> (Kava_types.shape, string) result) -> Written_type.t -> (Kava_types.shape, misnamed) result

val alias_shape : named:(string -> (Kava_types.shape, string) result) -> name:string -> Written_type.alias_body -> (Kava_types.shape, misnamed) result

val written_at : Tokens.t -> Tokens.index -> (reading, fault) result

val alias_body_at : Tokens.t -> Tokens.index -> name:string -> (alias_reading, fault) result
