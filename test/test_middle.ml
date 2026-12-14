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
let same_text name actual expected =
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
  same_text "the eleven found steps' words, in order" (String.concat " " (List.map Refusal.step_word words))
    "tokens reader claims ghosts tree expects defaults math searches builtins found";
  check "near miss: a rule past the ownership rules has no found word"
    (match Refusal.step_word Refusal.Handovers with _ -> false | exception Invalid_argument _ -> true)

(* ---- Edits: Edits.roc's test blocks, then each order rule's near miss ---- *)

let () =
  (* An insertion at a replacement's start goes before it, whichever was given first. *)
  let swapped = Edits.replacement (span 1 4) "(n = n + 1)" in
  let opened = Edits.insertion 1 "{ " in
  same_text "an insertion before a replacement at one start, given after it" (applied "xn++;" [ swapped; opened ]) "x{ (n = n + 1);";
  same_text "near miss: given before it, the same" (applied "xn++;" [ opened; swapped ]) "x{ (n = n + 1);";
  (* Insertions at one place are written in the order given. *)
  same_text "insertions at one place in the order given"
    (applied "ab" [ Edits.insertion 1 "y"; Edits.insertion 1 "z"; Edits.insertion 0 "x" ])
    "xayzb";
  same_text "near miss: the other order given, the other order written" (applied "ab" [ Edits.insertion 1 "z"; Edits.insertion 1 "y" ]) "azyb";
  (* Two replacements at one start keep the order given; the second overlaps. *)
  same_text "two replacements at one start overlap" (applied "abcd" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 3) "Y" ]) "<overlapping at 1>";
  same_text "near miss: a replacement starting where the last ends" (applied "abcd" [ Edits.replacement (span 2 3) "Y"; Edits.replacement (span 1 2) "X" ]) "aXYd";
  same_text "an insertion inside a replacement overlaps" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 2 "!" ]) "<overlapping at 2>";
  same_text "near miss: an insertion at a replacement's end" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 3 "!" ]) "a!d";
  (* The one maker of Replace sends an empty span to Insert, as the Roc's order tests the span. *)
  check "an empty replacement is an insertion" (match Edits.replacement (span 2 2) "t" with Edits.Insert { at = 2; text = "t" } -> true | _ -> false);
  check "near miss: a one-byte span is a replacement" (match Edits.replacement (span 2 3) "t" with Edits.Replace _ -> true | Edits.Insert _ -> false);
  same_text "an empty replacement goes before a replacement at its start"
    (applied "abc" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 1) "i" ])
    "aiXc";
  (* A replacement across lines keeps each line break, after its text. *)
  same_text "a replaced span's line breaks follow its text" (applied "a\nb\nc" [ Edits.replacement (span 0 4) "Z" ]) "Z\n\nc";
  same_text "no edits: the text as it is" (applied "a b\n" []) "a b\n"

let () =
  let cut_with text start stop side = applied text [ Edits.cut (Edits.deletion text (span start stop) side) ] in
  (* A clause's deletion takes the spaces before it. *)
  same_text "a clause's deletion takes the spaces before it" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_before) "function f(a) {\n";
  same_text "near miss: taking the spaces after it instead" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_after) "function f(a) {\n";
  check "near miss: the spans differ though the texts agree"
    (Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_before = span 13 28
    && Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_after = span 14 29);
  (* A ghost statement's deletion takes the spaces after it, keeping its line. *)
  same_text "a statement alone on its line takes the line's spaces" (cut_with "  ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "\nx\n";
  same_text "near miss: with a word before it on the line, only its side" (cut_with "a ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "a \nx\n";
  (* An argument's `own` is deleted with the space after it. *)
  same_text "`own` with the space after it" (cut_with "f(own a)" 2 5 Edits.Spaces_after) "f(a)";
  same_text "near miss: `own` with the spaces before it (none)" (cut_with "f(own a)" 2 5 Edits.Spaces_before) "f( a)";
  (* A deletion across lines keeps each line break. *)
  same_text "a deletion across lines keeps each line break" (cut_with "ghost {\n    a\n}\nb" 0 15 Edits.Spaces_after) "\n\n\nb";
  check "a tab and a carriage return are spaces" (Edits.deletion "a\t\r b c" (span 4 5) Edits.Spaces_before = span 1 5);
  check "near miss: a line break is no space" (Edits.deletion "a\n b c" (span 3 4) Edits.Spaces_before = span 2 4);
  check "at the text's end, the line ends" (Edits.deletion "x  " (span 0 1) Edits.Spaces_after = span 0 3)

let () =
  (* A blanked addition keeps its bytes' places as spaces, and the line break. *)
  same_text "blanking keeps each byte's place" (Edits.blanked "f(own a,\n b)" [ span 2 6 ]) "f(    a,\n b)";
  same_text "blanking across a line keeps the line break" (Edits.blanked "ab\ncd" [ span 1 4 ]) "a \n d";
  same_text "near miss: no spans, the text as it is" (Edits.blanked "ab\ncd" []) "ab\ncd"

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

(* ---- Kava_integers ---- *)

let () =
  let i32 = Kava_integers.range_of Kava_integers.I32 and i64 = Kava_integers.range_of Kava_integers.I64 in
  check "an i32's range is -2^31 to 2^31 - 1" (i32.low = -2147483648 && i32.high = 2147483647);
  check "an i64's range is ±(2^53 - 1)" (i64.low = -9007199254740991 && i64.high = 9007199254740991);
  check "near miss: 2^53 is past an i64's high" (i64.high + 1 = 9007199254740992 && i64.high < 9007199254740992)

(* ---- Kava_types: KavaTypes.roc's test blocks, then the spelling's order ---- *)

let () =
  let open Kava_types in
  (* An i32's check is the checked build's own test of its range. *)
  same_text "an i32's check" (Kava_types.check_text (Whole Kava_integers.I32) "x") "$kava_is_i32(x)";
  (* An array's check tests every item. *)
  same_text "an array's check tests every item" (Kava_types.check_text (Array_of Number) "xs")
    "(Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === \"number\"))";
  (* A record's check tests its keys exactly, then each field. *)
  same_text "a record's check" (Kava_types.check_text (Record [ ("a", Text) ]) "r") "($kava_is_record(r, [\"a\"]) && typeof r.a === \"string\")";
  same_text "a record's check names its fields as written, unsorted"
    (Kava_types.check_text (Record [ ("b", Boolean); ("a", Big) ]) "r")
    "($kava_is_record(r, [\"b\", \"a\"]) && typeof r.b === \"boolean\" && typeof r.a === \"bigint\")";
  same_text "nested arrays name their items apart"
    (Kava_types.check_text (Array_of (Array_of (Whole Kava_integers.I64))) "m")
    "(Array.isArray(m) && m.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2)))))";
  same_text "a Map's check" (Kava_types.check_text (Map_of (Text, Number)) "m")
    "(m instanceof Map && Array.from(m).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === \"string\" && typeof $kava_value_1 === \"number\"))";
  same_text "a Set's check" (Kava_types.check_text (Set_of (Whole Kava_integers.I32)) "s")
    "(s instanceof Set && Array.from(s).every(($kava_member_1) => $kava_is_i32($kava_member_1)))";
  same_text "an instance's check" (Kava_types.check_text (Instance "Point") "p") "p instanceof Point";
  (* The spelling sorts a record's `name: type` texts by their bytes. *)
  same_text "a record whose fields arrive unsorted spells them sorted"
    (spelling (Record [ ("name", Text); ("age", Whole Kava_integers.I32); ("id", Number) ]))
    "{ age: i32, id: number, name: string }";
  same_text "the texts sort, not the names: `a1: ` before `a: `" (spelling (Record [ ("a", Number); ("a1", Number) ])) "{ a1: number, a: number }";
  same_text "the empty record" (spelling (Record [])) "{  }";
  same_text "the other spellings"
    (String.concat " " (List.map spelling [ Array_of (Whole Kava_integers.I64); Map_of (Text, Set_of Text); Instance "C"; Big; Boolean ]))
    "i64[] Map<string, Set<string>> C bigint boolean";
  check "two records of the same fields in two orders are one type"
    (equal (Record [ ("x", Number); ("y", Text) ]) (Record [ ("y", Text); ("x", Number) ]));
  check "near miss: a field of another type is another type" (not (equal (Record [ ("x", Number); ("y", Text) ]) (Record [ ("y", Number); ("x", Number) ])));
  check "near miss: i32 is no i64" (not (equal (Whole Kava_integers.I32) (Whole Kava_integers.I64)))

(* ---- Type_syntax ---- *)

let read_type text n =
  match Type_syntax.shape_at (tokens_of text) (at n) with
  | Ok { shape; next } -> Printf.sprintf "%s, next %d" (Kava_types.spelling shape) (next :> int)
  | Error { at; why } -> Printf.sprintf "fault at %d: %s" (at :> int) why

let () =
  same_text "a word, then an array of it" (read_type "x: own Map<string, i64[]>[] = y" 2) "Map<string, i64[]>[], next 13";
  same_text "`lent` is carried, never a type" (read_type "lent number" 0) "number, next 2";
  same_text "near miss: `[` without `]` ends the type" (read_type "number[0]" 0) "number, next 1";
  same_text "a record, a trailing comma" (read_type "{ b: i32, a: string, } x" 0) "{ a: string, b: i32 }, next 10";
  check "the record keeps its written order"
    (match Type_syntax.shape_at (tokens_of "{ b: i32, a: string }") Tokens.first with
     | Ok { shape = Kava_types.Record [ ("b", _); ("a", _) ]; _ } -> true
     | _ -> false);
  same_text "a parenthesized type" (read_type "(i32)[]" 0) "i32[], next 5";
  same_text "a class's instance; `Map` without `<` is one" (read_type "Map x" 0) "Map, next 1";
  same_text "a Set of i32" (read_type "Set<i32> x" 0) "Set<i32>, next 4";
  same_text "a Map's key is no number" (read_type "Map<number, i64>" 0)
    "fault at 2: a Map's key or a Set's item is a string, an i32 or an i64, not number: a number may be NaN or -0, and an object is keyed by its identity: key by a string or an integer id";
  same_text "a `>>` closes two at once" (read_type "Map<string, Set<i32>>" 0) "fault at 7: a `>>` closes two types at once: write `> >`";
  same_text "near miss: `> >` closes both" (read_type "Map<string, Set<i32> >" 0) "Map<string, Set<i32>>, next 9";
  same_text "a Map without its comma" (read_type "Map<string i64>" 0) "fault at 3: expected `,` after a Map's key type: `Map<string, i64>`";
  same_text "a Set without its `>`" (read_type "Set<string" 0) "fault at 3: expected `>` to close a Map's or a Set's type";
  same_text "an unclosed parenthesis faults at End" (read_type "(number" 0) "fault at 2: expected `)` to close a type";
  same_text "a field without its colon" (read_type "{ a number }" 0) "fault at 2: expected `:` after a field's name in a record type";
  same_text "two fields without a comma" (read_type "{ a: number b: i32 }" 0) "fault at 4: expected `,` or `}` in a record type";
  same_text "a field's name is a name" (read_type "{ 1: number }" 0) "fault at 1: expected a field's name in a record type";
  same_text "an unclosed record faults at End" (read_type "{ a: i32," 0) "fault at 5: expected a field's name in a record type";
  same_text "no type at a punctuator" (read_type "= x" 0) "fault at 0: expected a type";
  same_text "no type past the end" (read_type "x" 5) "fault at 5: expected a type"

let () =
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
