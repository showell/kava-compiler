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

(* A string literal's text at [at]: a type only as a union variant's tag. *)
let tag_literal_at tokens at = match kind_at tokens at with Lexer.Text text -> Some text | _ -> None

let literal_type_refusal =
  Refusal_kinds.said Wrong @@ String.concat " "
    [ "a string literal is a type only as a union variant's `tag`, written first, in a type alias:";
      "`type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`" ]

(* A type and how many `>` of the token at its [next] its own closes took:
   a `>>` (or `>>>`) closes two (or three) type lists at once, the
   innermost taking the first `>`, so a list it closes only in part owes
   the rest to the lists around it (Steve 12-17: printed types paste back,
   and TypeScript's `Map<K, Set<T>>` reads). Only a Map's value or a Set's
   item can end owing; shape_at refuses one left owing. *)
let rec owing_at tokens at =
  let after_word = match kind_at tokens at with Lexer.Name ("own" | "lent") -> Tokens.next at | _ -> at in
  let* primary, owed = primary_at tokens after_word in
  let rec arrays shape next =
    if is_punct tokens next "[" && is_punct tokens (Tokens.next next) "]" then arrays (Array_of shape) (Tokens.plus next 2)
    else Ok ({ shape; next }, 0)
  in
  if owed > 0 then Ok (primary, owed) else arrays primary.shape primary.next

and shape_at tokens at =
  let* read, owed = owing_at tokens at in
  if owed > 0 then refused read.next "a `>` too many: this `>` closes more type lists than are open" else Ok read

and primary_at tokens at =
  match kind_at tokens at with
  | Lexer.Name "Map" when is_punct tokens (Tokens.next at) "<" ->
    let* key = key_at tokens (Tokens.plus at 2) in
    if not (is_punct tokens key.next ",") then refused key.next "expected `,` after a Map's key type: `Map<string, i64>`"
    else
      let* value, owed = owing_at tokens (Tokens.next key.next) in
      let* next, owed = closed_at tokens value.next ~owed in
      Ok ({ shape = Map_of (key.shape, value.shape); next }, owed)
  | Lexer.Name "Set" when is_punct tokens (Tokens.next at) "<" ->
    let* item = key_at tokens (Tokens.plus at 2) in
    let* next, owed = closed_at tokens item.next ~owed:0 in
    Ok ({ shape = Set_of item.shape; next }, owed)
  | Lexer.Name word -> Ok ({ shape = named_shape word; next = Tokens.next at }, 0)
  | Lexer.Punct "(" ->
    let* inner = shape_at tokens (Tokens.next at) in
    if is_punct tokens inner.next ")" then Ok ({ shape = inner.shape; next = Tokens.next inner.next }, 0)
    else refused inner.next "expected `)` to close a type"
  | Lexer.Punct "{" -> let* read = record_at tokens (Tokens.next at) in Ok (read, 0)
  | Lexer.Text _ -> refused at literal_type_refusal
  | _ -> refused at "expected a type"

(* A Map's key type or a Set's item type: a string or an integer, written
   out. A name is refused as it is read, before the aliases resolve, so its
   text fits both an alias of a string and a class. *)
and key_at tokens at =
  let* read = shape_at tokens at in
  match read.shape with
  | shape when is_key shape -> Ok read
  | Instance named ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is `string`, `i32` or `i64` written out,"; "not a name (`" ^ named ^ "`), even one that aliases a string:";
           "write the type itself, or key an object by a string or an integer id" ])
  | other ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is a string, an i32 or an i64,"; "not " ^ spelling other ^ ":";
           "a number may be NaN or -0, and an object is keyed by its identity:"; "key by a string or an integer id" ])

(* A Map's or a Set's close, at the token [at], of which the lists inside
   took [owed] `>`: past it when this takes its last `>`, else still at it,
   owing one more. *)
and closed_at tokens at ~owed =
  match kind_at tokens at with
  | Lexer.Punct (">" | ">>" | ">>>" as closers) ->
    if owed + 1 = String.length closers then Ok (Tokens.next at, 0) else Ok (at, owed + 1)
  | _ -> refused at "expected `>` to close a Map's or a Set's type"

(* A record's fields, from the token after its `{`, in written order. *)
and record_at tokens at =
  let rec fields written at =
    if is_punct tokens at "}" then Ok { shape = Record (List.rev written); next = Tokens.next at }
    else
      match kind_at tokens at with
      | Lexer.Name name ->
        if not (is_punct tokens (Tokens.next at) ":") then refused (Tokens.next at) "expected `:` after a field's name in a record type"
        else if tag_literal_at tokens (Tokens.plus at 2) <> None then refused (Tokens.plus at 2) literal_type_refusal
        else
          let* field = shape_at tokens (Tokens.plus at 2) in
          let written = (name, field.shape) :: written in
          if is_punct tokens field.next "," then fields written (Tokens.next field.next)
          else if is_punct tokens field.next "}" then fields written field.next
          else refused field.next "expected `,` or `}` in a record type"
      | _ -> refused at "expected a field's name in a record type"
  in
  fields [] at


(* Whether a union variant starts at [at]: `{ tag: "..."`. *)
let is_variant_start tokens at : bool =
  is_punct tokens at "{"
  && (match kind_at tokens (Tokens.next at) with Lexer.Name "tag" -> true | _ -> false)
  && is_punct tokens (Tokens.plus at 2) ":"
  && tag_literal_at tokens (Tokens.plus at 3) <> None

(* A union's variants from the `{` of its first, each `{ tag: "t", f: T, ... }`,
   joined by `|`; the payload's types are read as written and resolved by
   Type_aliases, which holds them to scalars. *)
let union_at tokens at ~name =
  (* The tags written so far, in a table: not a scan of the variants at
     each variant. *)
  let tags = Hashtbl.create 8 in
  let rec variants written_newest_first at =
    let tag = match tag_literal_at tokens (Tokens.plus at 3) with Some tag -> tag | None -> "" in
    let after = Tokens.plus at 4 in
    let* payload =
      if is_punct tokens after "}" then Ok { shape = Record []; next = Tokens.next after }
      else if is_punct tokens after "," then record_at tokens (Tokens.next after)
      else refused after "expected `,` or `}` after a variant's tag"
    in
    let fields = match payload.shape with Record fields -> fields | _ -> [] in
    if Hashtbl.mem tags tag then
      refused (Tokens.plus at 3)
        (Refusal_kinds.said Wrong @@ "the union `" ^ name ^ "` has two variants tagged \"" ^ tag ^ "\": a tag names one variant: rename one, or join their fields")
    else if List.mem_assoc "tag" fields then
      refused (Tokens.next at) (Refusal_kinds.said Wrong @@ "a variant of `" ^ name ^ "` writes `tag` twice: a variant's tag is written once, first")
    else
      let written = { tag; payload = fields } :: written_newest_first in
      Hashtbl.replace tags tag ();
      if is_punct tokens payload.next "|" then
        let start = Tokens.next payload.next in
        if is_variant_start tokens start then variants written start
        else
          refused start
            (Refusal_kinds.said Wrong @@ "every variant of the union `" ^ name
           ^ "` is a record whose first field is its `tag`, a string literal: `{ tag: \"Name\", ... }`")
      else
        match written with
        | [ only ] ->
          refused (Tokens.plus at 3)
            (Refusal_kinds.said Wrong @@ "`" ^ name ^ "` has one variant, \"" ^ only.tag
           ^ "\", so it is a record: drop its `tag`, or write a second variant after `|`")
        | _ -> Ok { shape = Union { name; variants = List.rev written }; next = payload.next }
  in
  variants [] at

let alias_type_at tokens at ~name =
  if is_variant_start tokens at then union_at tokens at ~name
  else
    let* read = shape_at tokens at in
    let is_tagged : bool = match read.shape with Record (("tag", _) :: _) -> true | _ -> false in
    if is_punct tokens read.next "|" && is_tagged then
      refused (Tokens.plus at 3)
        (Refusal_kinds.said Wrong @@ "a union variant's `tag` is a string literal, `tag: \"Name\"`, not a type: write the literal it holds")
    else if is_punct tokens read.next "|" then
      refused read.next
        (Refusal_kinds.said Unbuilt @@ String.concat " "
           [ "a union of anything but records tagged by their first field:";
             "a union is `type " ^ name ^ " = { tag: \"A\", ... } | { tag: \"B\", ... };`" ])
    else Ok read
