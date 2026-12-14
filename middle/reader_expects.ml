(* The rules of a top-level `expect e;`. Roc oracle: KavaReaderExpects. *)

module S = Reader_state

let expect_named = "`expect` is kava's: it states an example at the top level (`expect e;`), so a name can't be `expect`: rename it"

let is_expect_start (kind : Lexer.token_kind) : bool =
  Reader_syntax.is_clause_start kind || match kind with Punct ("(" | "[" | "-") -> true | _ -> false

let refuse_misplaced st =
  let next = (S.next_token st).kind in
  match next with
  | Punct "{" ->
    S.refuse st "`expect { ... }` blocks aren't supported: write `expect e;`, one boolean expression, at the program's top level"
  | _ when is_expect_start next -> S.refuse st "`expect` stands at the program's top level alone: move it out of its function or block"
  | _ -> S.refuse st expect_named

let joined_line st ~first =
  let stop = S.at st in
  let rec scan at depth =
    if at >= stop then None
    else
      let token = S.token_at st at in
      let is_joining : bool = match token.kind with Punct ("(" | "[" | "+" | "-") | Template_whole _ | Template_head _ -> true | _ -> false in
      if at > first && depth = 0 && token.before = Lexer.New_line && is_joining then Some at
      else
        let depth = match token.kind with Punct ("(" | "[" | "{") -> depth + 1 | Punct (")" | "]" | "}") -> depth - 1 | _ -> depth in
        scan (Tokens.next at) depth
  in
  scan first 0

let check_kept_apart st =
  let tokens = S.tokens st in
  let count = Tokens.count tokens in
  let stated_flags = Array.make count false in
  List.iter (fun (expected : Reader_facts.expected) -> stated_flags.((expected.keyword :> int)) <- true) (S.building st).expects;
  let rec scan (at : Tokens.index) =
    if (at :> int) < count then begin
      let is_name_used : bool =
        (Tokens.get tokens at).kind = Name "expect"
        && (not stated_flags.((at :> int)))
        && ((at :> int) = 0 || match (Tokens.get tokens (Tokens.previous at)).kind with Punct ("." | "?.") -> false | _ -> true)
      in
      if is_name_used then S.refuse_at st at expect_named else scan (Tokens.next at)
    end
  in
  scan Tokens.first
