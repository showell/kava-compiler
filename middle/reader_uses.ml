(* What the reader records as it passes a token. Roc oracle:
   KavaReaderUses. *)

module S = Reader_state

let add_charged st (charge : Reader_facts.charge) =
  let site = { Reader_facts.index = S.at st; charge } in
  S.record st (fun b -> { b with sites = site :: b.sites })

(* Whether a statement can start at a name after [previous], with the break
   [before] the name: a counted `s += e` becomes `$kava_grow(...), s += e`. *)
let is_statement_start (previous : Lexer.token_kind) (before : Lexer.break) : bool =
  match previous with
  | Punct (";" | "{" | "}" | ")") | Name ("else" | "do") -> true
  | Punct "]" | Name _ | Number _ | Text _ -> before = Lexer.New_line
  | _ -> false

let is_member_dot (kind : Lexer.token_kind) : bool = match kind with Punct ("." | "?.") -> true | _ -> false

let record_site st =
  match S.code st with
  | Ghostly | Clausal -> ()
  | Ordinary -> (
    let at = S.at st in
    let current = S.token st in
    let previous : Lexer.token_kind = if (at :> int) = 0 then Punct ";" else (S.previous_token st).kind in
    let after = (S.next_token st).kind in
    let back n = (S.token_at st (Tokens.back at n)).kind in
    let is_member : bool = is_member_dot previous in
    match (current.kind, after) with
    | Name word, Punct "(" when is_member ->
      (* `super.m()` calls the parent's `m` on `this`: no site. *)
      if back 2 <> Lexer.Name "super" then add_charged st (Called word)
    | Name word, Punct "+=" when (not is_member) && not (Reader_words.is_keyword word) ->
      if is_statement_start previous current.before then add_charged st (Grown word)
    | Name word, Punct "+" when previous = Punct "=" ->
      let is_field : bool = is_member_dot (back 3) in
      if (at :> int) >= 2 && back 2 = Lexer.Name word && not is_field then add_charged st (Grown_by word)
    | _ -> ())

let spread_met st =
  (match S.code st with Ordinary -> add_charged st Spread | Ghostly | Clausal -> ());
  S.advance st

let drop_pattern_spreads st ~opener ~sites_mark =
  (* The sites are newest first, and their indices fall: the place never
     moves back while a site is recorded (the class invariants' rewind
     reads clauses, which record none). So the newest site before the mark
     is the only one that could lie inside the bracket. *)
  (match sites_mark with (latest : Reader_facts.charged_site) :: _ -> assert (latest.index < opener) | [] -> ());
  match (S.token st).kind with
  | Punct "=" | Name ("of" | "in") ->
    let sites = (S.building st).sites in
    let added = S.added_since sites ~mark:sites_mark in
    let kept = List.filter (fun (site : Reader_facts.charged_site) -> site.charge <> Spread) added in
    let rebuilt = List.fold_left (fun newest_first site -> site :: newest_first) sites_mark kept in
    S.record st (fun b -> { b with sites = rebuilt })
  | _ -> ()

let name_met st word =
  let at = S.at st in
  let before = (S.previous_token st).kind in
  let after = S.next_token st in
  let is_field : bool = (at :> int) > 0 && is_member_dot before in
  let is_step : bool = match after.kind with Punct ("++" | "--") -> true | _ -> false in
  let is_postfix : bool = after.before = Lexer.Same_line && is_step in
  let is_compound : bool = match after.kind with Punct text -> Reader_syntax.is_compound_assignment text | _ -> false in
  let is_prefixed : bool = (at :> int) > 0 && match before with Punct ("++" | "--") -> true | _ -> false in
  let is_assigned : bool = match after.kind with Punct "=" -> true | _ -> false in
  let role : Reader_facts.role =
    if is_field && (is_assigned || is_compound || is_postfix) then Field_written
    else if is_field then Field
    else if is_assigned then Assigned
    else if is_compound || is_postfix || is_prefixed then Updated
    else Read
  in
  S.add_use st ~index:at ~name:word ~role

let bound_names st ~uses_mark =
  let added = S.added_since (S.building st).uses ~mark:uses_mark in
  List.filter_map (fun (met : Reader_facts.use) -> if met.role = Bound then Some met.name else None) added

let bound_name st =
  match (S.token st).kind with
  | Name word when not (Reader_words.is_keyword word) ->
    S.add_use st ~index:(S.at st) ~name:word ~role:Bound;
    S.advance st;
    Some word
  | _ -> None
