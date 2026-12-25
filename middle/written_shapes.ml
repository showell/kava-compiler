open Kava_types

type reading = { written : Written_type.t; next : Tokens.index }

type alias_reading = { body : Written_type.alias_body; next : Tokens.index }

type fault = { at : Tokens.index; why : string }

type misnamed = { position : Source_position.t; why : string }

let ( let* ) = Result.bind

let builtin_shape (builtin : Written_type.builtin) : shape =
  match builtin with
  | Number_word -> Number
  | I32_word -> Whole I32
  | I64_word -> Whole I64
  | String_word -> Text
  | Boolean_word -> Boolean
  | Bigint_word -> Big

let each_field ~named (fields : Written_type.field list) shaped =
  let rec each shaped_newest_first = function
    | [] -> Ok (List.rev shaped_newest_first)
    | (field : Written_type.field) :: rest ->
      let* found = shaped ~named field.written in
      each ((field.name, found) :: shaped_newest_first) rest
  in
  each [] fields

let rec shape ~named (written : Written_type.t) : (shape, misnamed) result =
  match written.form with
  | Builtin builtin -> Ok (builtin_shape builtin)
  | Named word -> ( match named word with Ok found -> Ok found | Error why -> Error { position = written.position; why })
  | Array_of inner ->
    let* item = shape ~named inner in
    Ok (Array_of item)
  | Record fields ->
    let* shaped = each_field ~named fields shape in
    Ok (Record shaped)
  | Map_type { key; value } ->
    let* key = shape ~named key in
    let* value = shape ~named value in
    Ok (Map_of (key, value))
  | Set_type item ->
    let* item = shape ~named item in
    Ok (Set_of item)

let alias_shape ~named ~name (body : Written_type.alias_body) : (shape, misnamed) result =
  match body with
  | Plain written -> shape ~named written
  | Variants variants ->
    let rec each shaped_newest_first = function
      | [] -> Ok (Union { name; variants = List.rev shaped_newest_first })
      | (written : Written_type.variant) :: rest ->
        let* payload = each_field ~named written.payload shape in
        each ({ tag = written.tag; payload } :: shaped_newest_first) rest
    in
    each [] variants

let moved (at : Tokens.index) n : Tokens.index = Tokens.plus at (n - (at :> int))

let tokens_fault at (fault : Written_type.fault) : fault = { at = moved at fault.at; why = fault.why }

let written_at tokens (at : Tokens.index) =
  match Written_type.read (Tokens.lexed tokens) (at :> int) with
  | Ok reading -> Ok { written = reading.read; next = moved at reading.next }
  | Error fault -> Error (tokens_fault at fault)

let alias_body_at tokens (at : Tokens.index) ~name =
  match Written_type.read_alias (Tokens.lexed tokens) (at :> int) ~name with
  | Ok reading -> Ok { body = reading.read; next = moved at reading.next }
  | Error fault -> Error (tokens_fault at fault)
