(* Reading a written type from the tokens. Roc oracle: KavaTypes.shape_at
   and the readers under it. *)

open Kava_types

type reading = { shape : shape; next : Tokens.index }

type fault = { at : Tokens.index; why : string }

let ( let* ) = Result.bind

let kind_at tokens at = (Tokens.get tokens at).kind

let is_punct tokens at text : bool = match kind_at tokens at with Lexer.Punct p -> String.equal p text | _ -> false

let refused at why = Error { at; why }

let named_shape = function
  | "number" -> Number
  | "i32" -> Whole I32
  | "i64" -> Whole I64
  | "string" -> Text
  | "boolean" -> Boolean
  | "bigint" -> Big
  | word -> Instance word

let rec shape_at tokens at =
  let after_word = match kind_at tokens at with Lexer.Name ("own" | "lent") -> Tokens.next at | _ -> at in
  let* primary = primary_at tokens after_word in
  let rec arrays shape next =
    if is_punct tokens next "[" && is_punct tokens (Tokens.next next) "]" then arrays (Array_of shape) (Tokens.plus next 2)
    else Ok { shape; next }
  in
  arrays primary.shape primary.next

and primary_at tokens at =
  match kind_at tokens at with
  | Lexer.Name "Map" when is_punct tokens (Tokens.next at) "<" ->
    let* key = key_at tokens (Tokens.plus at 2) in
    if not (is_punct tokens key.next ",") then refused key.next "expected `,` after a Map's key type: `Map<string, i64>`"
    else
      let* value = shape_at tokens (Tokens.next key.next) in
      let* next = closed_at tokens value.next in
      Ok { shape = Map_of (key.shape, value.shape); next }
  | Lexer.Name "Set" when is_punct tokens (Tokens.next at) "<" ->
    let* item = key_at tokens (Tokens.plus at 2) in
    let* next = closed_at tokens item.next in
    Ok { shape = Set_of item.shape; next }
  | Lexer.Name word -> Ok { shape = named_shape word; next = Tokens.next at }
  | Lexer.Punct "(" ->
    let* inner = shape_at tokens (Tokens.next at) in
    if is_punct tokens inner.next ")" then Ok { shape = inner.shape; next = Tokens.next inner.next }
    else refused inner.next "expected `)` to close a type"
  | Lexer.Punct "{" -> record_at tokens (Tokens.next at)
  | _ -> refused at "expected a type"

(* A Map's key type or a Set's item type: a string or an integer, written
   out. A name is refused as it is read, before the aliases resolve, so its
   text says to write the key out, whether the name is an alias of a string
   or a class. *)
and key_at tokens at =
  let* read = shape_at tokens at in
  match read.shape with
  | Text | Whole _ -> Ok read
  | Instance named ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is a string, an i32 or an i64 written out,"; "not a name like `" ^ named ^ "`, even an alias of one:";
           "write the key type out, not `" ^ named ^ "`, or key an object by a string or an integer id" ])
  | other ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is a string, an i32 or an i64,"; "not " ^ spelling other ^ ":";
           "a number may be NaN or -0, and an object is keyed by its identity:"; "key by a string or an integer id" ])

(* The token past a Map's or a Set's closing `>`. *)
and closed_at tokens at =
  match kind_at tokens at with
  | Lexer.Punct ">" -> Ok (Tokens.next at)
  | Lexer.Punct ">>" -> refused at "a `>>` closes two types at once: write `> >`"
  | _ -> refused at "expected `>` to close a Map's or a Set's type"

(* A record's fields, from the token after its `{`, in written order. *)
and record_at tokens at =
  let rec fields written at =
    if is_punct tokens at "}" then Ok { shape = Record (List.rev written); next = Tokens.next at }
    else
      match kind_at tokens at with
      | Lexer.Name name ->
        if not (is_punct tokens (Tokens.next at) ":") then refused (Tokens.next at) "expected `:` after a field's name in a record type"
        else
          let* field = shape_at tokens (Tokens.plus at 2) in
          let written = (name, field.shape) :: written in
          if is_punct tokens field.next "," then fields written (Tokens.next field.next)
          else if is_punct tokens field.next "}" then fields written field.next
          else refused field.next "expected `,` or `}` in a record type"
      | _ -> refused at "expected a field's name in a record type"
  in
  fields [] at
