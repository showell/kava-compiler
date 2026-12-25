open Kava_types

type reading = { shape : shape; next : Tokens.index }

type fault = { at : Tokens.index; why : string }

let builtin_shape (builtin : Written_type.builtin) : shape =
  match builtin with
  | Number_word -> Number
  | I32_word -> Whole I32
  | I64_word -> Whole I64
  | String_word -> Text
  | Boolean_word -> Boolean
  | Bigint_word -> Big

let rec shape (written : Written_type.t) : shape =
  match written.form with
  | Builtin builtin -> builtin_shape builtin
  | Named word -> Instance word
  | Array_of inner -> Array_of (shape inner)
  | Record fields -> Record (Long_lists.map (fun (field : Written_type.field) -> (field.name, shape field.written)) fields)
  | Map_type { key; value } -> Map_of (shape key, shape value)
  | Set_type item -> Set_of (shape item)

let alias_shape ~name (body : Written_type.alias_body) : shape =
  match body with
  | Plain written -> shape written
  | Variants variants ->
    let variant (written : Written_type.variant) : variant =
      { tag = written.tag; payload = Long_lists.map (fun (field : Written_type.field) -> (field.name, shape field.written)) written.payload }
    in
    Union { name; variants = Long_lists.map variant variants }

let moved (at : Tokens.index) n : Tokens.index = Tokens.plus at (n - (at :> int))

let tokens_fault at (fault : Written_type.fault) : fault = { at = moved at fault.at; why = fault.why }

let shape_at tokens (at : Tokens.index) =
  match Written_type.read (Tokens.lexed tokens) (at :> int) with
  | Ok reading -> Ok { shape = shape reading.read; next = moved at reading.next }
  | Error fault -> Error (tokens_fault at fault)

let alias_type_at tokens (at : Tokens.index) ~name =
  match Written_type.read_alias (Tokens.lexed tokens) (at :> int) ~name with
  | Ok reading -> Ok { shape = alias_shape ~name reading.read; next = moved at reading.next }
  | Error fault -> Error (tokens_fault at fault)
