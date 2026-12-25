type hold = Own_type | Lent_type

type t = { hold : hold option; form : form; position : Source_position.t }

and form = Builtin of builtin | Named of string | Array_of of t | Record of field list | Map_type of { key : t; value : t } | Set_type of t

and builtin = Number_word | I32_word | I64_word | String_word | Boolean_word | Bigint_word

and field = { name : string; written : t; position : Source_position.t }

type variant = { tag : string; payload : field list; position : Source_position.t }

type alias_body = Plain of t | Variants of variant list

type made = Map_arguments of { key : t; value : t } | Set_arguments of t

type fault = { at : int; why : string }

type 'a reading = { read : 'a; next : int }

let ( let* ) = Result.bind

let kind_at (tokens : Lexer.token array) at : Lexer.token_kind = if at < Array.length tokens then tokens.(at).kind else End

let position_at (tokens : Lexer.token array) at : Source_position.t = tokens.(min at (Array.length tokens - 1)).position

let is_punct tokens at text : bool = match kind_at tokens at with Lexer.Punct p -> String.equal p text | _ -> false

let refused at why = Error { at; why }

let tag_literal_at tokens at = match kind_at tokens at with Lexer.Text text -> Some text | _ -> None

let literal_type_refusal =
  Refusal_kinds.said Wrong @@ String.concat " "
    [ "a string literal is a type only as a union variant's `tag`, written first, in a type alias:";
      "`type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`" ]

let builtin_word word : builtin option =
  match word with
  | "number" -> Some Number_word
  | "i32" -> Some I32_word
  | "i64" -> Some I64_word
  | "string" -> Some String_word
  | "boolean" -> Some Boolean_word
  | "bigint" -> Some Bigint_word
  | _ -> None

let builtin_spelling (builtin : builtin) =
  match builtin with
  | Number_word -> "number"
  | I32_word -> "i32"
  | I64_word -> "i64"
  | String_word -> "string"
  | Boolean_word -> "boolean"
  | Bigint_word -> "bigint"

let is_key (builtin : builtin) : bool = match builtin with String_word | I32_word | I64_word -> true | Number_word | Boolean_word | Bigint_word -> false

let rec spelling (written : t) =
  match written.form with
  | Builtin builtin -> builtin_spelling builtin
  | Named word -> word
  | Array_of inner -> spelling inner ^ "[]"
  | Record fields ->
    let spelled = Long_lists.map (fun (field : field) -> field.name ^ ": " ^ spelling field.written) fields in
    "{ " ^ String.concat ", " (List.sort String.compare spelled) ^ " }"
  | Map_type { key; value } -> "Map<" ^ spelling key ^ ", " ^ spelling value ^ ">"
  | Set_type item -> "Set<" ^ spelling item ^ ">"

let rec owing_at tokens at =
  let hold, after_word = match kind_at tokens at with Lexer.Name "own" -> (Some Own_type, at + 1) | Lexer.Name "lent" -> (Some Lent_type, at + 1) | _ -> (None, at) in
  let* primary, owed = primary_at tokens after_word in
  let held (inner : t) : t = match hold with Some _ -> { inner with hold; position = position_at tokens at } | None -> inner in
  let rec arrays (inner : t) next =
    if is_punct tokens next "[" && is_punct tokens (next + 1) "]" then arrays { hold = None; form = Array_of inner; position = inner.position } (next + 2)
    else Ok ({ read = held inner; next }, 0)
  in
  if owed > 0 then Ok ({ primary with read = held primary.read }, owed) else arrays primary.read primary.next

and read tokens at =
  let* reading, owed = owing_at tokens at in
  if owed > 0 then refused reading.next "a `>` too many: this `>` closes more type lists than are open" else Ok reading

and primary_at tokens at =
  let position = position_at tokens at in
  let made form next = { read = { hold = None; form; position }; next } in
  match kind_at tokens at with
  | Lexer.Name "Map" when is_punct tokens (at + 1) "<" ->
    let* key = key_at tokens (at + 2) in
    if not (is_punct tokens key.next ",") then refused key.next "expected `,` after a Map's key type: `Map<string, i64>`"
    else
      let* value, owed = owing_at tokens (key.next + 1) in
      let* next, owed = closed_at tokens value.next ~owed in
      Ok (made (Map_type { key = key.read; value = value.read }) next, owed)
  | Lexer.Name "Set" when is_punct tokens (at + 1) "<" ->
    let* item = key_at tokens (at + 2) in
    let* next, owed = closed_at tokens item.next ~owed:0 in
    Ok (made (Set_type item.read) next, owed)
  | Lexer.Name word -> Ok (made (match builtin_word word with Some builtin -> Builtin builtin | None -> Named word) (at + 1), 0)
  | Lexer.Punct "(" ->
    let* inner = read tokens (at + 1) in
    if is_punct tokens inner.next ")" then Ok ({ inner with next = inner.next + 1 }, 0)
    else refused inner.next "expected `)` to close a type"
  | Lexer.Punct "{" -> let* fields = record_at tokens (at + 1) in Ok (made (Record fields.read) fields.next, 0)
  | Lexer.Text _ -> refused at literal_type_refusal
  | _ -> refused at "expected a type"

and key_at tokens at =
  let* reading = read tokens at in
  match reading.read.form with
  | Builtin builtin when is_key builtin -> Ok reading
  | Named named ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is `string`, `i32` or `i64` written out,"; "not a name (`" ^ named ^ "`), even one that aliases a string:";
           "write the type itself, or key an object by a string or an integer id" ])
  | _ ->
    refused at
      (String.concat " "
         [ "a Map's key or a Set's item is a string, an i32 or an i64,"; "not " ^ spelling reading.read ^ ":";
           "a number may be NaN or -0, and an object is keyed by its identity:"; "key by a string or an integer id" ])

and closed_at tokens at ~owed =
  match kind_at tokens at with
  | Lexer.Punct (">" | ">>" | ">>>" as closers) ->
    if owed + 1 = String.length closers then Ok (at + 1, 0) else Ok (at, owed + 1)
  | _ -> refused at "expected `>` to close a Map's or a Set's type"

and record_at tokens at =
  let rec fields written at =
    if is_punct tokens at "}" then Ok { read = List.rev written; next = at + 1 }
    else
      match kind_at tokens at with
      | Lexer.Name name ->
        if not (is_punct tokens (at + 1) ":") then refused (at + 1) "expected `:` after a field's name in a record type"
        else if tag_literal_at tokens (at + 2) <> None then refused (at + 2) literal_type_refusal
        else
          let* field = read tokens (at + 2) in
          let written = { name; written = field.read; position = position_at tokens at } :: written in
          if is_punct tokens field.next "," then fields written (field.next + 1)
          else if is_punct tokens field.next "}" then fields written field.next
          else refused field.next "expected `,` or `}` in a record type"
      | _ -> refused at "expected a field's name in a record type"
  in
  fields [] at


let read_made tokens at =
  let* primary, owed = primary_at tokens at in
  if owed > 0 then refused primary.next "a `>` too many: this `>` closes more type lists than are open"
  else
    match primary.read.form with
    | Map_type { key; value } -> Ok { read = Map_arguments { key; value }; next = primary.next }
    | Set_type item -> Ok { read = Set_arguments item; next = primary.next }
    | Builtin _ | Named _ | Array_of _ | Record _ -> invalid_arg "Written_type.read_made: read at a name other than Map or Set followed by `<`"

let is_variant_start tokens at : bool =
  is_punct tokens at "{"
  && (match kind_at tokens (at + 1) with Lexer.Name "tag" -> true | _ -> false)
  && is_punct tokens (at + 2) ":"
  && tag_literal_at tokens (at + 3) <> None

let union_at tokens at ~name =
  let tags = Hashtbl.create 8 in
  let rec variants written_newest_first at =
    let tag = match tag_literal_at tokens (at + 3) with Some tag -> tag | None -> "" in
    let after = at + 4 in
    let* payload =
      if is_punct tokens after "}" then Ok { read = []; next = after + 1 }
      else if is_punct tokens after "," then record_at tokens (after + 1)
      else refused after "expected `,` or `}` after a variant's tag"
    in
    if Hashtbl.mem tags tag then
      refused (at + 3)
        (Refusal_kinds.said Wrong @@ "the union `" ^ name ^ "` has two variants tagged \"" ^ tag ^ "\": a tag names one variant: rename one, or join their fields")
    else if List.exists (fun (field : field) -> String.equal field.name "tag") payload.read then
      refused (at + 1) (Refusal_kinds.said Wrong @@ "a variant of `" ^ name ^ "` writes `tag` twice: a variant's tag is written once, first")
    else
      let written = { tag; payload = payload.read; position = position_at tokens at } :: written_newest_first in
      Hashtbl.replace tags tag ();
      if is_punct tokens payload.next "|" then
        let start = payload.next + 1 in
        if is_variant_start tokens start then variants written start
        else
          refused start
            (Refusal_kinds.said Wrong @@ "every variant of the union `" ^ name
           ^ "` is a record whose first field is its `tag`, a string literal: `{ tag: \"Name\", ... }`")
      else
        match written with
        | [ only ] ->
          refused (at + 3)
            (Refusal_kinds.said Wrong @@ "`" ^ name ^ "` has one variant, \"" ^ only.tag
           ^ "\", so it is a record: drop its `tag`, or write a second variant after `|`")
        | _ -> Ok { read = Variants (List.rev written); next = payload.next }
  in
  variants [] at

let read_alias tokens at ~name =
  if is_variant_start tokens at then union_at tokens at ~name
  else
    let* reading = read tokens at in
    let is_tagged : bool = match reading.read.form with Record ({ name = "tag"; _ } :: _) -> true | _ -> false in
    if is_punct tokens reading.next "|" && is_tagged then
      refused (at + 3)
        (Refusal_kinds.said Wrong @@ "a union variant's `tag` is a string literal, `tag: \"Name\"`, not a type: write the literal it holds")
    else if is_punct tokens reading.next "|" then
      refused reading.next
        (Refusal_kinds.said Unbuilt @@ String.concat " "
           [ "a union of anything but records tagged by their first field:";
             "a union is `type " ^ name ^ " = { tag: \"A\", ... } | { tag: \"B\", ... };`" ])
    else Ok { reading with read = Plain reading.read }
