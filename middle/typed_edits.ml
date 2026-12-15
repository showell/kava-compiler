(* Strip mode's edits for what the type rules proved, and the search edits.
   Roc oracle: KavaTypingEdits.roc:16-159. *)

(* The token at [position]: kava places every trap and search at a token,
   so a place no token holds is kava's bug (the Roc's index_at answers 0
   there, the U6-U9 design's fact 10). *)
let token_index tokens (position : Lexer.source_position) =
  match Tokens.index_at_offset tokens position.offset with
  | Some index -> index
  | None -> invalid_arg (Printf.sprintf "Typed_edits: no token starts at line %d, column %d" position.line position.column)

(* The span of the token at [index]. *)
let token_span tokens index : Edits.span = { start = Tokens.start_offset tokens index; stop = Tokens.end_offset tokens index }

(* From the token at [first] to the end of the one at [last]. *)
let tokens_span tokens ~first ~last : Edits.span = { start = Tokens.start_offset tokens first; stop = Tokens.end_offset tokens last }

(* The call whose callee name is at [name]: its `(`, its `)`, and its first
   comma at depth 0 (the `(` when it has none), as the Roc scans: only
   `(`, `[` and `{` are stepped over. *)
type call_tokens = { opened : Tokens.index; closed : Tokens.index; comma : Tokens.index }

let call_tokens tokens name =
  let opened = Tokens.next name in
  let closed = Tokens.back (Tokens.past_closing tokens opened) 1 in
  let rec comma_after (at : Tokens.index) =
    if (at :> int) >= (closed :> int) then opened
    else
      match (Tokens.get tokens at).kind with
      | Punct "," -> at
      | Punct ("(" | "[" | "{") -> comma_after (Tokens.past_closing tokens at)
      | _ -> comma_after (Tokens.next at)
  in
  { opened; closed; comma = comma_after (Tokens.next opened) }

(* `divTrunc(a, b)` as `Math.trunc((a) / (b))`, by [rounding]. *)
let division_edits tokens name ~rounding =
  let call = call_tokens tokens name in
  [
    Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) ("Math." ^ rounding ^ "((");
    Edits.replacement (token_span tokens call.comma) ") / (";
    Edits.replacement (token_span tokens call.closed) "))";
  ]

(* `wrapI32(x)` as `((x) | 0)`, JavaScript's own ToInt32. *)
let wrap_edits tokens name =
  let call = call_tokens tokens name in
  [ Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) "(("; Edits.replacement (token_span tokens call.closed) ") | 0)" ]

let trap_edits tokens (trap : Trap.t) =
  match trap.operation with
  | Kept _ | Integer_trap (Converted, _) -> [ Edits.cut (token_span tokens (token_index tokens trap.position)) ]
  | Integer_trap (Divided, _) -> division_edits tokens (token_index tokens trap.position) ~rounding:"trunc"
  | Integer_trap (Floored, _) -> division_edits tokens (token_index tokens trap.position) ~rounding:"floor"
  | Integer_trap (Wrapped, _) -> wrap_edits tokens (token_index tokens trap.position)
  | Integer_trap ((Overflow | Remainder | Negated | Compound _ | Stepped _ | Absolute | Powered), _) | Item_trap _ -> []

let strip_edits tokens traps = Long_lists.concat_map (trap_edits tokens) traps

(* One search's edits: its name and `(` as `(`, its first comma as
   `).indexOf(`. *)
let search_call_edits tokens position =
  let name = token_index tokens position in
  let call = call_tokens tokens name in
  [ Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) "("; Edits.replacement (token_span tokens call.comma) ").indexOf(" ]

let search_edits tokens searches = Long_lists.concat_map (search_call_edits tokens) searches
