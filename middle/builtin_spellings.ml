let named_tokens tokens (chosen : string -> 'a option) =
  let rec walk (at : Tokens.index) found =
    if (at :> int) > (Tokens.end_index tokens :> int) then List.rev found
    else
      let token = Tokens.get tokens at in
      let found = match token.kind with Name name -> (match chosen name with Some x -> (at, token, x) :: found | None -> found) | _ -> found in
      walk (Tokens.next at) found
  in
  walk Tokens.first []

let edited_elsewhere = Typing_shapes.reserved_names

let spelled_by_strip =
  List.filter
    (fun name -> Ast.js_spelling name <> name && not (List.mem name edited_elsewhere) && not (Builtin_table.is_only_called name))
    (Long_lists.append Builtin_table.method_names Builtin_table.global_names)

let js_spellings =
  let table = Hashtbl.create 64 in
  List.iter (fun name -> Hashtbl.replace table name (Ast.js_spelling name)) spelled_by_strip;
  table

let js_spelled name = Hashtbl.find_opt js_spellings name

let strip_edits ~(cuts : Edits.span list) tokens =
  let rec kept (cuts : Edits.span list) named edits =
    match named with
    | [] -> List.rev edits
    | (at, _, js) :: rest -> (
      let span : Edits.span = { start = Tokens.start_offset tokens at; stop = Tokens.end_offset tokens at } in
      match cuts with
      | (cut : Edits.span) :: later when cut.stop < span.stop -> kept later named edits
      | (cut : Edits.span) :: _ when cut.start <= span.start -> kept cuts rest edits
      | _ -> kept cuts rest (Edits.replacement span js :: edits))
  in
  kept (List.sort (fun (a : Edits.span) (b : Edits.span) -> compare a.stop b.stop) cuts) (named_tokens tokens js_spelled) []

let kava_names = List.sort_uniq compare (Long_lists.append Builtin_table.method_names (Long_lists.append Builtin_table.global_names Typing_shapes.reserved_names))

let kava_by_js =
  let table = Hashtbl.create 256 in
  List.iter
    (fun kava ->
      let js = Ast.js_spelling kava in
      if js <> kava && not (Hashtbl.mem table js) then Hashtbl.replace table js kava)
    kava_names;
  table

let kava_of_js name = Hashtbl.find_opt kava_by_js name

let respelled_text written kava =
  Printf.sprintf "builtins: kava spells `%s` as `%s`: its builtins are snake_case, and a name of your own is spelled apart from them (section 2.19)" written kava

let spellings_held (reader : Reader_facts.t) : (unit, Refusal.t) result =
  match named_tokens reader.tokens kava_of_js with
  | [] -> Ok ()
  | (_, (token : Lexer.token), kava) :: _ ->
    let name = match token.kind with Name name -> name | _ -> kava in
    Error
      {
        Refusal.rule = Builtins;
        why = respelled_text name kava;
        position = token.position;
      }
