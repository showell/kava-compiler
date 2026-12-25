let named_tokens tokens (chosen : string -> 'a option) =
  let rec walk (at : Tokens.index) found =
    if (at :> int) > (Tokens.end_index tokens :> int) then List.rev found
    else
      let token = Tokens.get tokens at in
      let found = match token.kind with Name name -> (match chosen name with Some x -> (at, token, x) :: found | None -> found) | _ -> found in
      walk (Tokens.next at) found
  in
  walk Tokens.first []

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
