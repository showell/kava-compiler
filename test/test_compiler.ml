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

let () =
  check "a Latin-1 byte in a string is a fault" (fault_of "let s = \"caf\xe9\";" = Some "a source that is not UTF-8");
  check "half a character at the end is a fault" (fault_of "x \xc3" = Some "a source that is not UTF-8");
  check "a UTF-8 character in a string is read" (match Lexer.tokens_of "let s = \"caf\xc3\xa9\";" with Ok _ -> true | Error _ -> false);
  check "a NUL is still its own fault" (fault_of "a\000\xe9" = Some "a NUL byte in the source");
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
