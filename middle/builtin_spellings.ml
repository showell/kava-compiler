let named_tokens tokens (chosen : string -> 'a option) =
  let rec walk (at : Tokens.index) found =
    if (at :> int) > (Tokens.end_index tokens :> int) then List.rev found
    else
      let token = Tokens.get tokens at in
      let found = match token.kind with Name name -> (match chosen name with Some x -> (at, token, x) :: found | None -> found) | _ -> found in
      walk (Tokens.next at) found
  in
  walk Tokens.first []

let js_spelled name = if Builtin_table.is_method_name name && Ast.js_spelling name <> name then Some (Ast.js_spelling name) else None

let renamed_methods = List.filter (fun name -> Ast.js_spelling name <> name) Builtin_table.method_names

let strip_edits tokens = Long_lists.map (fun (at, _, js) -> Edits.replacement { start = Tokens.start_offset tokens at; stop = Tokens.end_offset tokens at } js) (named_tokens tokens js_spelled)

let spellings_held (reader : Reader_facts.t) : (unit, Refusal.t) result =
  match named_tokens reader.tokens Builtin_table.method_named_in_js with
  | [] -> Ok ()
  | (_, (token : Lexer.token), kava) :: _ ->
    let name = match token.kind with Name name -> name | _ -> kava in
    Error
      {
        Refusal.rule = Builtins;
        why = Printf.sprintf "builtins: kava spells `%s` as `%s`: its builtins are snake_case, and a name of your own is spelled apart from them (section 2.19)" name kava;
        position = token.position;
      }
