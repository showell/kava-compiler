(* The hand-written middle's unit tests (middle/): each Roc test block of
   the modules it answers for, translated as a case, and each rule beside a
   near miss. The corpus holds the reader whole at its own compare; these
   hold the base modules' corners, which no corpus program need reach. *)

open Middle

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

(* [actual] beside [expected], both shown when they differ. *)
let check_text name actual expected =
  incr checks;
  if actual <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got:      %S\n  expected: %S\n" name actual expected
  end

let span start stop : Edits.span = { start; stop }

let applied text edits = match Edits.text_with text edits with Ok made -> made | Error (`Overlapping at) -> Printf.sprintf "<overlapping at %d>" at

(* ---- Refusal ---- *)

let () =
  let words = Refusal.[ Tokens; Reader; Claims; Ghosts; Parse; Expects; Defaults; Math; Searches; Builtins; Ownership ] in
  check_text "the eleven found steps' words, in order" (String.concat " " (List.map Refusal.step_word words))
    "tokens reader claims ghosts tree expects defaults math searches builtins found";
  check "near miss: a rule past the ownership rules has no found word"
    (match Refusal.step_word Refusal.Handovers with _ -> false | exception Invalid_argument _ -> true)

(* ---- Edits: Edits.roc's test blocks, then each order rule's near miss ---- *)

let () =
  (* An insertion at a replacement's start goes before it, whichever was given first. *)
  let swapped = Edits.replacement (span 1 4) "(n = n + 1)" in
  let opened = Edits.insertion 1 "{ " in
  check_text "an insertion before a replacement at one start, given after it" (applied "xn++;" [ swapped; opened ]) "x{ (n = n + 1);";
  check_text "near miss: given before it, the same" (applied "xn++;" [ opened; swapped ]) "x{ (n = n + 1);";
  (* Insertions at one place are written in the order given. *)
  check_text "insertions at one place in the order given"
    (applied "ab" [ Edits.insertion 1 "y"; Edits.insertion 1 "z"; Edits.insertion 0 "x" ])
    "xayzb";
  check_text "near miss: the other order given, the other order written" (applied "ab" [ Edits.insertion 1 "z"; Edits.insertion 1 "y" ]) "azyb";
  (* Two replacements at one start keep the order given; the second overlaps. *)
  check_text "two replacements at one start overlap" (applied "abcd" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 3) "Y" ]) "<overlapping at 1>";
  check_text "near miss: a replacement starting where the last ends" (applied "abcd" [ Edits.replacement (span 2 3) "Y"; Edits.replacement (span 1 2) "X" ]) "aXYd";
  check_text "an insertion inside a replacement overlaps" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 2 "!" ]) "<overlapping at 2>";
  check_text "near miss: an insertion at a replacement's end" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 3 "!" ]) "a!d";
  (* The one maker of Replace sends an empty span to Insert, as the Roc's order tests the span. *)
  check "an empty replacement is an insertion" (match Edits.replacement (span 2 2) "t" with Edits.Insert { at = 2; text = "t" } -> true | _ -> false);
  check "near miss: a one-byte span is a replacement" (match Edits.replacement (span 2 3) "t" with Edits.Replace _ -> true | Edits.Insert _ -> false);
  check_text "an empty replacement goes before a replacement at its start"
    (applied "abc" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 1) "i" ])
    "aiXc";
  (* A replacement across lines keeps each line break, after its text. *)
  check_text "a replaced span's line breaks follow its text" (applied "a\nb\nc" [ Edits.replacement (span 0 4) "Z" ]) "Z\n\nc";
  check_text "no edits: the text as it is" (applied "a b\n" []) "a b\n"

let () =
  let cut_with text start stop side = applied text [ Edits.cut (Edits.deletion text (span start stop) side) ] in
  (* A clause's deletion takes the spaces before it. *)
  check_text "a clause's deletion takes the spaces before it" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_before) "function f(a) {\n";
  check_text "near miss: taking the spaces after it instead" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_after) "function f(a) {\n";
  check "near miss: the spans differ though the texts agree"
    (Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_before = span 13 28
    && Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_after = span 14 29);
  (* A ghost statement's deletion takes the spaces after it, keeping its line. *)
  check_text "a statement alone on its line takes the line's spaces" (cut_with "  ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "\nx\n";
  check_text "near miss: with a word before it on the line, only its side" (cut_with "a ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "a \nx\n";
  (* An argument's `own` is deleted with the space after it. *)
  check_text "`own` with the space after it" (cut_with "f(own a)" 2 5 Edits.Spaces_after) "f(a)";
  check_text "near miss: `own` with the spaces before it (none)" (cut_with "f(own a)" 2 5 Edits.Spaces_before) "f( a)";
  (* A deletion across lines keeps each line break. *)
  check_text "a deletion across lines keeps each line break" (cut_with "ghost {\n    a\n}\nb" 0 15 Edits.Spaces_after) "\n\n\nb";
  check "a tab and a carriage return are spaces" (Edits.deletion "a\t\r b c" (span 4 5) Edits.Spaces_before = span 1 5);
  check "near miss: a line break is no space" (Edits.deletion "a\n b c" (span 3 4) Edits.Spaces_before = span 2 4);
  check "at the text's end, the line ends" (Edits.deletion "x  " (span 0 1) Edits.Spaces_after = span 0 3)

let () =
  (* A blanked addition keeps its bytes' places as spaces, and the line break. *)
  check_text "blanking keeps each byte's place" (Edits.blanked "f(own a,\n b)" [ span 2 6 ]) "f(    a,\n b)";
  check_text "blanking across a line keeps the line break" (Edits.blanked "ab\ncd" [ span 1 4 ]) "a \n d";
  check_text "near miss: no spans, the text as it is" (Edits.blanked "ab\ncd" []) "ab\ncd"

(* ---- Tokens ---- *)

let tokens_of text = match Tokens.of_text text with Ok t -> t | Error _ -> failwith ("the lexer refused " ^ text)

(* The index [n] from the first. *)
let at n = Tokens.plus Tokens.first n

let past text n = (Tokens.past_closing (tokens_of text) (at n) :> int)

(* KavaState.past_closing's loop, written once here, as the table's oracle. *)
let roc_past_closing t (index : Tokens.index) =
  let rec walk depth (i : Tokens.index) =
    let kind = (Tokens.get t i).kind in
    let depth =
      match kind with
      | Punct ("(" | "[" | "{") | Template_head _ -> depth + 1
      | Punct (")" | "]" | "}") | Template_tail _ -> max 0 (depth - 1)
      | _ -> depth
    in
    let next = Tokens.next i in
    if depth = 0 || kind = Lexer.End then next else walk depth next
  in
  walk 0 index

let () =
  check "the close of `(a, [b])` is past its `)`" (past "(a, [b]) => c" 0 = 7);
  check "near miss: the inner `[` closes at its own `]`" (past "(a, [b]) => c" 3 = 6);
  check "a token that opens nothing gives the next" (past "(a, [b])" 1 = 2);
  check "a closer gives the next, depth saturating at 0" (past "(a) ] b" 3 = 4);
  check "a close of any kind closes the innermost opener" (past "(a] b)" 0 = 3);
  check "an unclosed opener gives End's index + 1" (past "[a, b" 0 = 5);
  check "near miss: closed, it gives its closer's + 1" (past "[a, b]" 0 = 5);
  check "a template's head opens and its tail closes" (past "`a${b}c` d" 0 = 3);
  check "a template's middle neither opens nor closes" (past "`a${b}c${d}e` f" 0 = 5);
  check "near miss: from the middle, the next" (past "`a${b}c${d}e` f" 2 = 3);
  check "an index past End gives itself + 1" (past "a" 9 = 10);
  check "End gives End + 1" (past "a" 1 = 2);
  let t = tokens_of "ab  (c)" in
  check "start and end bytes" (Tokens.start_offset t (at 1) = 4 && Tokens.end_offset t (at 1) = 5);
  check "End's start is the text's length, past the end too" (Tokens.start_offset t (at 4) = 7 && Tokens.start_offset t (at 40) = 7);
  check "get past the end is End" ((Tokens.get t (at 40)).kind = Lexer.End && (Tokens.end_index t :> int) = 4);
  check "the token at an offset" (Tokens.index_at_offset t 4 = Some (at 1) && Tokens.index_at_offset t 0 = Some Tokens.first);
  check "near miss: no token starts inside one, or in a gap" (Tokens.index_at_offset t 1 = None && Tokens.index_at_offset t 3 = None);
  check "a lexer fault is the lexer's" (match Tokens.of_text "a 'b" with Error { why = "a string that never ends"; _ } -> true | _ -> false)

(* The table against the Roc's loop at every token of every corpus program. *)
let rec kava_files folder =
  Array.fold_left
    (fun found name ->
      let path = Filename.concat folder name in
      if Sys.is_directory path then found @ kava_files path else if Filename.check_suffix name ".kava" then path :: found else found)
    [] (Sys.readdir folder)

let read_file path = In_channel.with_open_bin path In_channel.input_all

let () =
  let programs = kava_files "../oracles/middle/programs" in
  let tokens_seen = ref 0 and wrong = ref [] in
  List.iter
    (fun path ->
      match Tokens.of_text (read_file path) with
      | Error _ -> ()
      | Ok t ->
        for n = 0 to Tokens.count t do
          incr tokens_seen;
          if Tokens.past_closing t (at n) <> roc_past_closing t (at n) then wrong := Printf.sprintf "%s token %d" path n :: !wrong
        done)
    programs;
  check
    (Printf.sprintf "past_closing is the Roc's loop at every corpus token (%d programs, %d tokens; first wrong: %s)" (List.length programs) !tokens_seen
       (match List.rev !wrong with w :: _ -> w | [] -> "none"))
    (List.length programs > 1500 && !wrong = [])

let () =
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
