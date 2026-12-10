(* The hand-owned compiler's rules that no oracle can hold: Roc's Str is
   always UTF-8, so the oracles have no source that is not. *)

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let fault_of text = match Lexer.tokens_of text with Ok _ -> None | Error (fault : Lexer.fault) -> Some fault.why

(* The parser's state at the first token of [text]. *)
let state_of text : Parser_basics.state =
  match Lexer.tokens_of text with
  | Error _ -> failwith ("the lexer refused " ^ text)
  | Ok tokens ->
    { tokens = Array.of_list (List.rev (Roc.Rlist.fold_left (fun listed token -> token :: listed) [] tokens)); token_index = 0;
      functions = 0; enclosing = Roc.Rlist.empty; class_names = Roc.Rlist.empty; classes = Roc.Rlist.empty; receiver = No_receiver }

let () =
  check "a Latin-1 byte in a string is a fault" (fault_of "let s = \"caf\xe9\";" = Some "a source that is not UTF-8");
  check "half a character at the end is a fault" (fault_of "x \xc3" = Some "a source that is not UTF-8");
  check "a UTF-8 character in a string is read" (match Lexer.tokens_of "let s = \"caf\xc3\xa9\";" with Ok _ -> true | Error _ -> false);
  check "a NUL is still its own fault" (fault_of "a\000\xe9" = Some "a NUL byte in the source");
  (* ParserBasics' lookahead over the token array, each beside its near miss. *)
  check "the close of `(a, [b])` is its `)`" (Parser_basics.matching_close (state_of "(a, [b]) => c") = 6);
  check "an arrow function's start" (Parser_basics.is_arrow_start (state_of "(a, [b]) => c"));
  check "a parenthesized operand is no arrow's start" (not (Parser_basics.is_arrow_start (state_of "(a) + b")));
  check "an unclosed bracket's close is the end token" (Parser_basics.matching_close (state_of "[a, b") = 4);
  check "after an unclosed pattern: the end token, never past it" ((Parser_basics.after_binding (state_of "[a, b")).token_index = 4);
  check "after a closed pattern: the token past its close" ((Parser_basics.after_binding (state_of "[a] = b")).token_index = 3);
  check "a pattern assignment" (Parser_basics.is_pattern_assignment (state_of "[a] = b"));
  check "a bracket followed by another operator is no pattern assignment" (not (Parser_basics.is_pattern_assignment (state_of "[a] + b")));
  let at_end = Parser_basics.next_state (state_of "") in
  check "the next token at the end is the end token" (Parser_basics.is_end at_end && (match (Parser_basics.next_token at_end).kind with End -> true | _ -> false));
  let enclosing = Roc.Rlist.of_list Parser_basics.[ Loop_label "a"; Looping; Block_label "b"; Loop_label "a" ] in
  check "a label's number is its innermost use" (Parser_basics.label_number enclosing "a" = 2 && Parser_basics.label_number enclosing "b" = 1);
  check "a label not in force numbers 0, as in the Roc" (Parser_basics.label_number enclosing "c" = 0);
  check "`var` is refused with its reason" (Parser_basics.unsupported_word "var" = Some "unsupported: `var` (use `let` or `const`)");
  check "`let` is no unsupported word" (Parser_basics.unsupported_word "let" = None);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
