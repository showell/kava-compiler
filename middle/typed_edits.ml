let token_index tokens (position : Lexer.source_position) =
  match Tokens.index_at_offset tokens position.offset with
  | Some index -> index
  | None -> invalid_arg (Printf.sprintf "Typed_edits: no token starts at line %d, column %d" position.line position.column)

let tokens_span tokens ~first ~last : Edits.span = { start = Tokens.start_offset tokens first; stop = Tokens.end_offset tokens last }

let token_span tokens index = tokens_span tokens ~first:index ~last:index

type call_tokens = { opened : Tokens.index; first_comma : Tokens.index option; ending : Edits.span }

let call_tokens tokens name =
  let opened = Tokens.next name in
  let closed = Tokens.back (Tokens.past_closing tokens opened) 1 in
  let before_closed = Tokens.back closed 1 in
  let has_trailing_comma : bool = (before_closed :> int) > (opened :> int) && (Tokens.get tokens before_closed).kind = Punct "," in
  let rec comma_after (at : Tokens.index) =
    if (at :> int) >= (closed :> int) then None
    else
      match (Tokens.get tokens at).kind with
      | Punct "," -> Some at
      | Punct ("(" | "[" | "{") -> comma_after (Tokens.past_closing tokens at)
      | _ -> comma_after (Tokens.next at)
  in
  let first_comma = match comma_after (Tokens.next opened) with Some comma when has_trailing_comma && comma = before_closed -> None | found -> found in
  let ending = if has_trailing_comma then tokens_span tokens ~first:before_closed ~last:closed else token_span tokens closed in
  { opened; first_comma; ending }

let comma_span tokens name call =
  match call.first_comma with
  | Some comma -> token_span tokens comma
  | None -> invalid_arg (Printf.sprintf "Typed_edits: a call at byte %d with one argument where more are proved" (Tokens.start_offset tokens name))

let division_edits tokens name ~rounding =
  let call = call_tokens tokens name in
  [
    Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) ("Math." ^ rounding ^ "((");
    Edits.replacement (comma_span tokens name call) ") / (";
    Edits.replacement call.ending "))";
  ]

let wrap_edits tokens name =
  let call = call_tokens tokens name in
  [ Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) "(("; Edits.replacement call.ending ") | 0)" ]

let conversion_edits tokens name =
  let call = call_tokens tokens name in
  let has_trailing_comma : bool = call.ending.stop - call.ending.start > 1 in
  Edits.cut (token_span tokens name) :: (if has_trailing_comma then [ Edits.replacement call.ending ")" ] else [])

let trap_edits tokens (trap : Trap.t) =
  match trap.operation with
  | Kept _ | Integer_trap (Converted, _) -> conversion_edits tokens (token_index tokens trap.position)
  | Integer_trap (Divided, _) -> division_edits tokens (token_index tokens trap.position) ~rounding:"trunc"
  | Integer_trap (Floored, _) -> division_edits tokens (token_index tokens trap.position) ~rounding:"floor"
  | Integer_trap (Wrapped, _) -> wrap_edits tokens (token_index tokens trap.position)
  | Integer_trap ((Overflow | Remainder | Negated | Compound _ | Stepped _ | Absolute | Powered), _) | Item_trap _ | Made_length | Narrowed _ -> []

let strip_edits tokens traps = Long_lists.concat_map (trap_edits tokens) traps

let own_call_edits tokens calls =
  Long_lists.concat_map
    (fun (callee, position) ->
      let name = token_index tokens position in
      if callee = "print_line" then [ Edits.replacement (token_span tokens name) "console.log" ]
      else if callee = "range" then
        let call = call_tokens tokens name in
        [ Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) "Array.from({ length: "; Edits.replacement call.ending " }, (_, i) => i)" ]
      else
        let call = call_tokens tokens name in
        [ Edits.replacement (tokens_span tokens ~first:name ~last:call.opened) "("; Edits.replacement (comma_span tokens name call) ").indexOf(" ])
    calls
