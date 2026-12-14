(* A KavaScript program read. Roc oracle: KavaReader. *)

module S = Reader_state

(* `expect e;` at the top level: the passes read `e;` in its place, and
   strip, checked and counted modes erase it whole. An expression that
   starts with `(`, `[` or `-` follows a `;`, and the expect ends with its
   own `;`. *)
let expect_statement st =
  let next = (S.next_token st).kind in
  if next = Punct "{" || not (Reader_expects.is_expect_start next) then Reader_expects.refuse_misplaced st;
  let keyword = S.at st in
  let follows_semicolon = (keyword :> int) = 0 || (S.previous_token st).kind = Punct ";" in
  let is_joining : bool = match next with Punct ("(" | "[" | "-") -> true | _ -> false in
  if is_joining && not follows_semicolon then
    S.refuse st
      ("an `expect` whose expression starts with " ^ S.spelling st (Tokens.next keyword) ^ " follows a `;`: end the statement before it with `;`");
  S.advance st;
  Reader_grammar.expression st Statement_end;
  let missing = "an `expect` ends with `;`" in
  (match Reader_expects.joined_line st ~first:(Tokens.next keyword) with
   | Some joined -> S.refuse_at st joined (missing ^ ": the line starting with " ^ S.spelling st joined ^ " reads as part of the `expect` above it")
   | None -> ());
  if not (S.is_punct st ";") then S.refuse st (missing ^ ", not " ^ S.spelling st (S.at st));
  let semicolon = S.at st in
  S.advance st;
  S.record st (fun b -> { b with expects = { keyword; semicolon } :: b.expects })

let statements st () =
  while (S.token st).kind <> End do
    if S.is_punct st "}" then S.refuse st "a `}` that closes nothing";
    if S.is_word st "expect" then expect_statement st else Reader_grammar.statement st
  done;
  Reader_expects.check_kept_apart st

exception Crashed of string

let read_unguarded ~file text =
  match Tokens.of_text text with
  | Error (fault : Lexer.fault) -> Error { Refusal.rule = Tokens; why = fault.why; position = fault.position }
  | Ok tokens -> (
    match Type_aliases.scanned tokens with
    | Error fault -> Error { Refusal.rule = Reader; why = fault.why; position = (Tokens.get tokens fault.at).position }
    | Ok aliases ->
      let st = S.create ~file ~text tokens aliases in
      S.read_whole st (statements st))
let read ~file text =
  try read_unguarded ~file text with
  | Stack_overflow -> raise (Crashed "the reader ran out of stack")
  | Out_of_memory -> raise (Crashed "the reader ran out of memory")
