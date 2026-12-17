(* `own`, `lent` and `inout`. Roc oracle: KavaReaderHolds. *)

module S = Reader_state

let is_held_opener st word : bool =
  let next = (S.next_token st).kind in
  let is_opener : bool = match next with Punct ("[" | "{" | "(") -> true | _ -> false in
  let is_named : bool =
    (S.at st :> int) <> 0 && match (S.previous_token st).kind with Punct ("." | "?.") | Name "function" -> true | _ -> false
  in
  let is_hold_word : bool = match word with "own" | "lent" | "inout" -> true | _ -> false in
  is_hold_word && is_opener && not is_named

let held_opener_fault word (opener : Lexer.token_kind) =
  let named = match opener with Punct "[" -> "`const xs = [...]`" | _ -> "`const o = {...}`" in
  let ownerless = "a literal has no owner to lend from" in
  let does =
    match word with
    | "own" -> "hands over a variable: a literal has no owner to hand it over"
    | "inout" -> "lends a variable for change: " ^ ownerless ^ "; name it first (" ^ named ^ ")"
    | _ -> "lends a variable: " ^ ownerless
  in
  let bare = "name it first (" ^ named ^ ") or pass it bare" in
  match opener with
  | Punct "(" ->
    let placed = "`" ^ word ^ "` goes before a variable's bare name, `" ^ word ^ " a`" in
    let call = "JavaScript reads `" ^ word ^ "(...)` as a call of a function `" ^ word ^ "`" in
    placed ^ ": " ^ call ^ ", which KavaScript doesn't allow: drop the parentheses"
  | _ -> if word = "inout" then "`inout` " ^ does else "`" ^ word ^ "` " ^ does ^ "; " ^ bare

let loan_outside_call_fault st =
  (* A named loan: `lent` right after `=`, and back from there, past a
     type (`: V`) and earlier declarators (`let a = 0, w = ...`), the
     statement's `const`, `let` or `var`, before any `;`, brace or
     parenthesis. *)
  let is_named_loan : bool =
    (S.at st :> int) > 0
    && (S.previous_token st).kind = Punct "="
    &&
    let rec back (index : Tokens.index) steps =
      if steps > 256 || (index :> int) = 0 then false
      else
        let index = Tokens.previous index in
        match (S.token_at st index).kind with
        | Name ("const" | "let" | "var") -> true
        | Punct (";" | "{" | "}" | "(" | ")" | "=>") | Name "return" -> false
        | _ -> back index (steps + 1)
    in
    back (Tokens.previous (S.at st)) 0
  in
  if is_named_loan then
    Refusal_kinds.said Unbuilt "a loan can't be given a name yet: pass `lent xs[k]` straight to a function's `lent` parameter, and write a helper with `lent` parameters where it is read twice"
  else
    Refusal_kinds.said Wrong
      "a loan lives only for its call, so it can't be returned, stored, written in a literal or used as an operand: pass the loan to a function, and build a new value there"

let word_cut st index = Edits.deletion (S.text st) { start = Tokens.start_offset (S.tokens st) index; stop = Tokens.end_offset (S.tokens st) index } Edits.Spaces_after

let add_argument_hold st index (hold : Kava_types.hold) =
  let held = { Reader_facts.argument_offset = Tokens.start_offset (S.tokens st) index; hold } in
  S.record st (fun b -> { b with argument_holds = held :: b.argument_holds })

(* `own a` from `own`, its name whole when [is_whole], else the fault [fix]. *)
let handed_name st ~is_whole ~fix =
  let from = S.at st in
  let named = Tokens.next from in
  let name = match (S.token_at st named).kind with Name word when is_whole -> word | _ -> S.refuse st fix in
  (match S.code st with Ordinary -> () | Ghostly | Clausal -> S.refuse st "a ghost or a clause can't hand a value over");
  let tokens = S.tokens st in
  let poisoned =
    Edits.replacement { start = Tokens.start_offset tokens from; stop = Tokens.end_offset tokens named }
      (Check_texts.handed_over ~file:(S.file st) ~name ~line:(S.token st).position.line)
  in
  S.add_edits st ~strip_cuts:[ word_cut st from ] ~checked_edits:[ poisoned ];
  S.add_use st ~index:named ~name ~role:Handed;
  add_argument_hold st named Owned;
  S.set_place st (Tokens.plus from 2)

let handover st =
  let is_whole : bool = match (S.token_at st (Tokens.plus (S.at st) 2)).kind with Punct ("," | ")") -> true | _ -> false in
  handed_name st ~is_whole ~fix:"`own` hands over a variable: write `own <name>`"

let assigned_handover st =
  let after = S.token_at st (Tokens.plus (S.at st) 2) in
  let is_end : bool = match after.kind with Punct (";" | "," | ")" | "}") | End -> true | _ -> after.before = Lexer.New_line in
  handed_name st ~is_whole:is_end ~fix:"`own` after `=` hands over a variable: write `= own <name>`"

let lending_for_change st =
  let from = S.at st in
  let named = Tokens.next from in
  let name =
    match ((S.token_at st named).kind, (S.token_at st (Tokens.plus from 2)).kind) with
    | Name word, Punct ("," | ")") -> word
    | _ -> S.refuse st "`inout` lends a variable for change: write `inout <name>`"
  in
  (match S.code st with Ordinary -> () | Ghostly | Clausal -> S.refuse st "a ghost or a clause can't lend a value for change");
  let cut = word_cut st from in
  S.add_edits st ~strip_cuts:[ cut ] ~checked_edits:[ Edits.cut cut ];
  S.add_use st ~index:named ~name ~role:Read;
  add_argument_hold st named In_out;
  S.set_place st (Tokens.plus from 2)

let owned_marked st =
  let from = S.at st in
  let declaring = Tokens.next from in
  let is_const : bool = match (S.token_at st declaring).kind with Name "const" -> true | _ -> false in
  (match S.code st with Ordinary -> () | Ghostly | Clausal -> S.refuse st "a ghost or a clause can't declare an owned value");
  let name_index = Tokens.plus from 2 in
  let is_named : bool = match (S.token_at st name_index).kind with Name word -> not (Reader_words.is_keyword word) | _ -> false in
  if not is_named then S.refuse st "`own let` and `own const` declare a name: write `own let <name> = ...`";
  let cut = word_cut st from in
  let tokens = S.tokens st in
  let checked =
    if is_const then [ Edits.cut cut; Edits.replacement { start = Tokens.start_offset tokens declaring; stop = Tokens.end_offset tokens declaring } "let" ]
    else [ Edits.cut cut ]
  in
  S.add_edits st ~strip_cuts:[ cut ] ~checked_edits:checked;
  let owned = { Reader_facts.name_offset = Tokens.start_offset tokens name_index; is_fixed = is_const } in
  S.record st (fun b -> { b with owned_declared = owned :: b.owned_declared })

type held_word = Own | Lent | In_out | Unheld

let held_word st =
  if not (S.is_next_on_line st && Reader_syntax.is_clause_start (S.next_token st).kind) then Unheld
  else if S.is_word st "own" then Own
  else if S.is_word st "lent" then Lent
  else if S.is_word st "inout" then In_out
  else Unheld

let lent_marked st ~keyword ~first ~place =
  let tokens = S.tokens st in
  let text = S.one_line st { first; past = S.at st } in
  let said = Check_texts.string_literal ("kava: lent " ^ text ^ " failed: it was written (" ^ place ^ ")") in
  let opened = Edits.replacement { start = Tokens.start_offset tokens keyword; stop = Tokens.start_offset tokens first } "$kava_lend(" in
  let closed = Edits.insertion (Tokens.end_offset tokens (Tokens.previous (S.at st))) (", " ^ said ^ ")") in
  S.add_edits st ~strip_cuts:[ word_cut st keyword ] ~checked_edits:[ opened; closed ];
  add_argument_hold st first Lent
