open Harness

open Middle
open Middle_pins

let span start stop : Edits.span = { start; stop }

let applied text edits = match Edits.text_with text edits with Ok made -> made | Error (`Overlapping at) -> Printf.sprintf "<overlapping at %d>" at

let () =
  let words = Refusal.[ Tokens; Reader; Claims; Ghosts; Parse; Expects; Defaults; Math; Calls_only; Builtins; Ownership ] in
  same "the eleven found steps' words, in order" (String.concat " " (List.map Refusal.step_word words))
    "tokens reader claims ghosts tree expects defaults math calls-only builtins found";
  let later = Refusal.[ Handovers; Block_functions; Early_calls; Cost; Enforced_only; Typing; Contracts; Arity ] in
  same "the read steps' words, in order, as `kava-proved 1` prints them" (String.concat " " (List.map Refusal.step_word later))
    "handovers block-functions early-calls cost enforced-only typing contracts arity"

let () =
  let swapped = Edits.replacement (span 1 4) "(n = n + 1)" in
  let opened = Edits.insertion 1 "{ " in
  same "an insertion before a replacement at one start, given after it" (applied "xn++;" [ swapped; opened ]) "x{ (n = n + 1);";
  same "near miss: given before it, the same" (applied "xn++;" [ opened; swapped ]) "x{ (n = n + 1);";
  same "insertions at one place in the order given"
    (applied "ab" [ Edits.insertion 1 "y"; Edits.insertion 1 "z"; Edits.insertion 0 "x" ])
    "xayzb";
  same "near miss: the other order given, the other order written" (applied "ab" [ Edits.insertion 1 "z"; Edits.insertion 1 "y" ]) "azyb";
  same "two replacements at one start overlap" (applied "abcd" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 3) "Y" ]) "<overlapping at 1>";
  same "near miss: a replacement starting where the last ends" (applied "abcd" [ Edits.replacement (span 2 3) "Y"; Edits.replacement (span 1 2) "X" ]) "aXYd";
  same "an insertion inside a replacement overlaps" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 2 "!" ]) "<overlapping at 2>";
  same "near miss: an insertion at a replacement's end" (applied "abcd" [ Edits.cut (span 1 3); Edits.insertion 3 "!" ]) "a!d";
  check "an empty replacement is an insertion" (match Edits.replacement (span 2 2) "t" with Edits.Insert { at = 2; text = "t" } -> true | _ -> false);
  check "near miss: a one-byte span is a replacement" (match Edits.replacement (span 2 3) "t" with Edits.Replace _ -> true | Edits.Insert _ -> false);
  same "an empty replacement goes before a replacement at its start"
    (applied "abc" [ Edits.replacement (span 1 2) "X"; Edits.replacement (span 1 1) "i" ])
    "aiXc";
  same "a replaced span's line breaks follow its text" (applied "a\nb\nc" [ Edits.replacement (span 0 4) "Z" ]) "Z\n\nc";
  same "no edits: the text as it is" (applied "a b\n" []) "a b\n"

let () =
  let cut_with text start stop side = applied text [ Edits.cut (Edits.deletion text (span start stop) side) ] in
  same "a clause's deletion takes the spaces before it" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_before) "function f(a) {\n";
  same "near miss: taking the spaces after it instead" (cut_with "function f(a) requires a > 0 {\n" 14 28 Edits.Spaces_after) "function f(a) {\n";
  check "near miss: the spans differ though the texts agree"
    (Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_before = span 13 28
    && Edits.deletion "function f(a) requires a > 0 {\n" (span 14 28) Edits.Spaces_after = span 14 29);
  same "a statement alone on its line takes the line's spaces" (cut_with "  ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "\nx\n";
  same "near miss: with a word before it on the line, only its side" (cut_with "a ghost total += 1;\nx\n" 2 19 Edits.Spaces_after) "a \nx\n";
  same "`own` with the space after it" (cut_with "f(own a)" 2 5 Edits.Spaces_after) "f(a)";
  same "near miss: `own` with the spaces before it (none)" (cut_with "f(own a)" 2 5 Edits.Spaces_before) "f( a)";
  same "a deletion across lines keeps each line break" (cut_with "ghost {\n    a\n}\nb" 0 15 Edits.Spaces_after) "\n\n\nb";
  check "a tab and a carriage return are spaces" (Edits.deletion "a\t\r b c" (span 4 5) Edits.Spaces_before = span 1 5);
  check "near miss: a line break is no space" (Edits.deletion "a\n b c" (span 3 4) Edits.Spaces_before = span 2 4);
  check "at the text's end, the line ends" (Edits.deletion "x  " (span 0 1) Edits.Spaces_after = span 0 3)

let () =
  same "blanking keeps each byte's place" (Edits.blanked "f(own a,\n b)" [ span 2 6 ]) "f(    a,\n b)";
  same "blanking across a line keeps the line break" (Edits.blanked "ab\ncd" [ span 1 4 ]) "a \n d";
  same "near miss: no spans, the text as it is" (Edits.blanked "ab\ncd" []) "ab\ncd"

let tokens_of text = match Tokens.of_text text with Ok t -> t | Error _ -> failwith ("the lexer refused " ^ text)

let at n = Tokens.plus Tokens.first n

let past text n = (Tokens.past_closing (tokens_of text) (at n) :> int)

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

let rec kava_files folder =
  Array.fold_left
    (fun found name ->
      let path = Filename.concat folder name in
      if Sys.is_directory path then found @ kava_files path else if Filename.check_suffix name ".kava" then path :: found else found)
    [] (Sys.readdir folder)

let read_file path = In_channel.with_open_bin path In_channel.input_all

let () =
  let programs = kava_files "../test_programs" in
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
  let i32 = Kava_integers.range Kava_integers.I32 and i64 = Kava_integers.range Kava_integers.I64 in
  check "an i32's range is -2^31 to 2^31 - 1" (i32.low = -2147483648.0 && i32.high = 2147483647.0);
  check "an i64's range is ±(2^53 - 1)" (i64.low = -9007199254740991.0 && i64.high = 9007199254740991.0);
  check "near miss: 2^53 is past an i64's high" (i64.high +. 1.0 = 9007199254740992.0 && i64.high < 9007199254740992.0)

let () =
  let open Kava_types in
  same "an i32's check" (Kava_types.check_text (Whole Kava_integers.I32) "x") "$kava_is_i32(x)";
  same "an array's check tests every item" (Kava_types.check_text (Array_of Number) "xs")
    "(Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === \"number\"))";
  same "a record's check" (Kava_types.check_text (Record [ ("a", Text) ]) "r") "($kava_is_record(r, [\"a\"]) && typeof r.a === \"string\")";
  same "a record's check names its fields as written, unsorted"
    (Kava_types.check_text (Record [ ("b", Boolean); ("a", Big) ]) "r")
    "($kava_is_record(r, [\"b\", \"a\"]) && typeof r.b === \"boolean\" && typeof r.a === \"bigint\")";
  same "nested arrays name their items apart"
    (Kava_types.check_text (Array_of (Array_of (Whole Kava_integers.I64))) "m")
    "(Array.isArray(m) && m.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2)))))";
  same "a Map's check" (Kava_types.check_text (Map_of (Text, Number)) "m")
    "(m instanceof Map && Array.from(m).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === \"string\" && typeof $kava_value_1 === \"number\"))";
  same "a Set's check" (Kava_types.check_text (Set_of (Whole Kava_integers.I32)) "s")
    "(s instanceof Set && Array.from(s).every(($kava_member_1) => $kava_is_i32($kava_member_1)))";
  same "an instance's check" (Kava_types.check_text (Instance "Point") "p") "p instanceof Point";
  same "a record whose fields arrive unsorted spells them sorted"
    (spelling (Record [ ("name", Text); ("age", Whole Kava_integers.I32); ("id", Number) ]))
    "{ age: i32, id: number, name: string }";
  same "the texts sort, not the names: `a1: ` before `a: `" (spelling (Record [ ("a", Number); ("a1", Number) ])) "{ a1: number, a: number }";
  same "the empty record" (spelling (Record [])) "{  }";
  same "the other spellings"
    (String.concat " " (List.map spelling [ Array_of (Whole Kava_integers.I64); Map_of (Text, Set_of Text); Instance "C"; Big; Boolean ]))
    "i64[] Map<string, Set<string>> C bigint boolean";
  check "two records of the same fields in two orders are one type"
    (equal (Record [ ("x", Number); ("y", Text) ]) (Record [ ("y", Text); ("x", Number) ]));
  check "near miss: a field of another type is another type" (not (equal (Record [ ("x", Number); ("y", Text) ]) (Record [ ("y", Number); ("x", Number) ])));
  check "near miss: i32 is no i64" (not (equal (Whole Kava_integers.I32) (Whole Kava_integers.I64)))

let read_type text n =
  match Type_syntax.shape_at (tokens_of text) (at n) with
  | Ok { shape; next } -> Printf.sprintf "%s, next %d" (Kava_types.spelling shape) (next :> int)
  | Error { at; why } -> Printf.sprintf "fault at %d: %s" (at :> int) why

let () =
  same "a word, then an array of it" (read_type "x: own Map<string, i64[]>[] = y" 2) "Map<string, i64[]>[], next 13";
  same "`lent` is carried, never a type" (read_type "lent number" 0) "number, next 2";
  same "near miss: `[` without `]` ends the type" (read_type "number[0]" 0) "number, next 1";
  same "a record, a trailing comma" (read_type "{ b: i32, a: string, } x" 0) "{ a: string, b: i32 }, next 10";
  check "the record keeps its written order"
    (match Type_syntax.shape_at (tokens_of "{ b: i32, a: string }") Tokens.first with
     | Ok { shape = Kava_types.Record [ ("b", _); ("a", _) ]; _ } -> true
     | _ -> false);
  same "a parenthesized type" (read_type "(i32)[]" 0) "i32[], next 5";
  same "a class's instance; `Map` without `<` is one" (read_type "Map x" 0) "Map, next 1";
  same "a Set of i32" (read_type "Set<i32> x" 0) "Set<i32>, next 4";
  same "a Map's key is no number" (read_type "Map<number, i64>" 0)
    "fault at 2: a Map's key or a Set's item is a string, an i32 or an i64, not number: a number may be NaN or -0, and an object is keyed by its identity: key by a string or an integer id";
  same "a `>>` closes two at once" (read_type "Map<string, Set<i32>> x" 0) "Map<string, Set<i32>>, next 8";
  same "a `>>>` closes three" (read_type "Map<string, Map<i64, Set<i32>>> x" 0) "Map<string, Map<i64, Set<i32>>>, next 12";
  same "near miss: a `>>` with one list open is a `>` too many" (read_type "Set<i32>> x" 0)
    "fault at 3: a `>` too many: this `>` closes more type lists than are open";
  same "near miss: `> >>` closes one more than is open" (read_type "Map<string, Set<i32> >>" 0)
    "fault at 8: a `>` too many: this `>` closes more type lists than are open";
  same "near miss: `> >` closes both" (read_type "Map<string, Set<i32> >" 0) "Map<string, Set<i32>>, next 9";
  same "a Map without its comma" (read_type "Map<string i64>" 0) "fault at 3: expected `,` after a Map's key type: `Map<string, i64>`";
  same "a Set without its `>`" (read_type "Set<string" 0) "fault at 3: expected `>` to close a Map's or a Set's type";
  same "an unclosed parenthesis faults at End" (read_type "(number" 0) "fault at 2: expected `)` to close a type";
  same "a field without its colon" (read_type "{ a number }" 0) "fault at 2: expected `:` after a field's name in a record type";
  same "two fields without a comma" (read_type "{ a: number b: i32 }" 0) "fault at 4: expected `,` or `}` in a record type";
  same "a field's name is a name" (read_type "{ 1: number }" 0) "fault at 1: expected a field's name in a record type";
  same "an unclosed record faults at End" (read_type "{ a: i32," 0) "fault at 5: expected a field's name in a record type";
  same "no type at a punctuator" (read_type "= x" 0) "fault at 0: expected a type";
  same "no type past the end" (read_type "x" 5) "fault at 5: expected a type"

let () =
  same "a string literal escapes quotes and backslashes" (Check_texts.string_literal "a \"b\" \\ c") "\"a \\\"b\\\" \\\\ c\"";
  same "a line break is escaped; a tab, a CR and a byte above 127 are not"
    (Check_texts.string_literal "a\nb\tc\rd\xc3\xa9") "\"a\\nb\tc\rd\xc3\xa9\"";
  let failure : Check_texts.failure = { file = "f.kava"; what = "requires x > 0"; line = 3 } in
  same "a guard" (Check_texts.guard "x > 0" failure) "if (!(x > 0)) $kava_fail(\"kava: requires x > 0 failed (f.kava, line 3)\");";
  let typed_n : Check_texts.parameter =
    { name = Named "n"; shape = Typed { shape = Whole Kava_integers.I32; written = "i32" }; hold = Shared; rest = false; line = 3; index = Tokens.first }
  in
  let contract : Check_texts.contract =
    { parameters = [ { typed_n with shape = Untyped }; typed_n ]; result = Void; required = []; ensured = []; invariants = []; olds = [] }
  in
  same "each typed parameter guarded by its place"
    (String.concat "; " (List.map (fun (g : Check_texts.edge_guard) -> Printf.sprintf "%d %s" g.argument_index (Check_texts.edge_guard_test g)) (Check_texts.edge_guards contract)))
    "1 $kava_is_i32($kava_a[1])";
  same "near miss: a rest parameter tests the arguments from its place"
    (String.concat "; "
       (List.map (fun (g : Check_texts.edge_guard) -> Check_texts.edge_guard_test g ^ " / " ^ g.what) (Check_texts.edge_guards { contract with parameters = [ { typed_n with rest = true } ] })))
    "$kava_is_i32($kava_a.slice(0)) / type n: i32";
  same "a pattern is never guarded" (string_of_int (List.length (Check_texts.edge_guards { contract with parameters = [ { typed_n with name = Patterned } ] }))) "0";
  let lent_xs : Check_texts.parameter = { typed_n with name = Named "xs"; shape = Untyped; hold = Lent; line = 4 } in
  let full : Check_texts.contract =
    { parameters = [ lent_xs; typed_n ];
      result = Typed_result { typed = { shape = Text; written = "string" }; line = 5 };
      required = [ { text = "n > 0"; code = "n > 0"; line = 6 } ];
      ensured = [ { text = "result != old(n)"; code = "result != $kava_old_n"; line = 7 } ];
      invariants = [ { text = "this.k >= 0"; code = "this.k >= 0"; line = 8 } ];
      olds = [ { local = "$kava_old_n"; code = "n" } ] }
  in
  same "the entry: types, requires, olds, then lent"
    (Check_texts.entry_checks "f.kava" full)
    "if (!($kava_is_i32(n))) $kava_fail(\"kava: type n: i32 failed (f.kava, line 3)\"); if (!(n > 0)) $kava_fail(\"kava: requires n > 0 failed (f.kava, line 6)\"); const $kava_old_n = (n); xs = $kava_lend(xs, \"kava: lent xs failed: it was written (f.kava, line 4)\");";
  same "the exits: the result's type, ensures, then invariants"
    (Check_texts.exit_checks "f.kava" full)
    "if (!(typeof result === \"string\")) $kava_fail(\"kava: type result: string failed (f.kava, line 5)\"); if (!(result != $kava_old_n)) $kava_fail(\"kava: ensures result != old(n) failed (f.kava, line 7)\"); if (!(this.k >= 0)) $kava_fail(\"kava: invariant this.k >= 0 failed (f.kava, line 8)\");";
  same "near miss: no contract, no checks" (let bare = { contract with parameters = [] } in Check_texts.entry_checks "f.kava" bare ^ Check_texts.exit_checks "f.kava" bare) "";
  same "a hand-over's poison" (Check_texts.handed_over ~file:"f.kava" ~name:"a" ~line:2)
    "((v) => (a = $kava_poison(\"kava: a is spent: it was handed over (f.kava, line 2)\"), v))($kava_live(a))";
  let checked = read_file "../oracles/middle/programs/found-extra/reader-escapes.kava.checked.js" in
  let rec holds text piece at = at + String.length piece <= String.length text && (String.sub text at (String.length piece) = piece || holds text piece (at + 1)) in
  check "a checked build's helpers, byte for byte as kava writes them" (holds checked ("\n" ^ Check_texts.helpers ^ "function $kava_trap(") 0)

let () =
  let roots text = Option.map Claim_sizes.roots (Claim_sizes.parse text) in
  check "a size's roots are its names" (roots "xs.length + ys.length" = Some [ "xs"; "ys" ]);
  check "a sum's roots" (roots "n + m" = Some [ "n"; "m" ]);
  check "a parameter called `length` is a name" (roots "length" = Some [ "length" ]);
  check "a call is no sum" (Claim_sizes.parse "Math.min(xs.length, ys.length)" = None);
  same "spaces out" (Claim_sizes.without_spaces "0 <= k && k <= n") "0<=k&&k<=n";
  check "a difference's roots are both its names" (roots "n - k + xs.length" = Some [ "n"; "k"; "xs" ]);
  check "near miss: a difference's smaller side is one name" (Claim_sizes.parse "n - xs.length" = None);
  check "a name starting with a digit is none" (Claim_sizes.parse "1n" = None && Claim_sizes.parse "" = None);
  check "the text is kept as written" (Option.map (fun (size : Claim_sizes.claim_size) -> size.text) (Claim_sizes.parse "n +  m") = Some "n +  m");
  same "an unread size's message" (Claim_sizes.unread_text "f(n)")
    "the claim's size `f(n)` isn't a sum of names and `.length`s, `xs.length + k`, or a difference `a - b` only when the function's `requires` proves `0 <= b` and `b <= a`: write the size as one"

let expression_text source =
  match Parser.unresolved_program source with
  | Ok { statements = [ Expression code ]; _ } -> Expression_text.spelling code
  | Ok _ -> "<not one expression statement>"
  | Error fault -> "<fault: " ^ fault.why ^ ">"

let () =
  List.iter
    (fun (source, expected) -> same ("spelling " ^ source) (expression_text source) expected)
    [ ("a + b * c;", "a + (b * c)");
      ("(a + b) * c;", "(a + b) * c");
      ("!(a && b);", "!(a && b)");
      ("-x.y;", "-x.y");
      ("typeof a ?? b;", "typeof a ?? b");
      ("a ? b : c ? d : e;", "a ? b : (c ? d : e)");
      ("xs[i + 1] = f(a, ...b);", "xs[i + 1] = f(a, ...b)");
      ("o.k += (a = 1);", "o.k += (a = 1)");
      ("x ||= y;", "x ??= y");
      ("++n;", "++n");
      ("n--;", "n--");
      ("new Map([[\"a\", [1]]]);", "new Map([...])");
      ("o?.k?.[0]?.(z);", "o?.k?.[0]?.(z)");
      ("f(\"q\\\"\\n\", `t`, {}, () => 1, null, undefined, true);", "f(\"q\\\"\\n\", a template, { ... }, a function, null, undefined, true)");
      ("~a >>> 2;", "~a >>> 2") ];
  List.iter
    (fun (value, expected) -> same (Printf.sprintf "number_text %h" value) (Expression_text.number_text value) expected)
    [ (0., "0"); (-0., "0"); (12., "12"); (0.5, "0.5"); (1e-7, "1e-7"); (0.0001, "0.0001"); (1.5e-5, "1.5e-5");
      (9007199254740993., "9007199254740992"); (1e21, "1e21"); (123456789012345680000., "1.2345678901234568e20");
      (-2.5, "-2.5"); (-3., "-3"); (Float.infinity, "inf"); (Float.nan, "nan") ]

let () =
  let open Kava_types in
  let resident =
    Record
      [ ("id", Whole Kava_integers.I64); ("name", Text); ("district", Text); ("age", Whole Kava_integers.I32); ("house", Whole Kava_integers.I32);
        ("job", Text) ]
  in
  let day = Record [ ("sums", Array_of (Whole Kava_integers.I32)); ("residents", Array_of resident) ] in
  let line_433 = {|  { const result = { sums, residents }; if (!(($kava_is_record(result, ["sums", "residents"]) && (Array.isArray(result.sums) && result.sums.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(result.residents) && result.residents.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["id", "name", "district", "age", "house", "job"]) && $kava_is_i64($kava_item_1.id) && typeof $kava_item_1.name === "string" && typeof $kava_item_1.district === "string" && $kava_is_i32($kava_item_1.age) && $kava_is_i32($kava_item_1.house) && typeof $kava_item_1.job === "string")))))) $kava_fail("kava: type result: Day failed (city.kava, line 212)"); return result; }|} in
  let guarded = "if (!(" ^ Kava_types.check_text day "result" ^ ")) $kava_fail(" in
  let rec holds at = at + String.length guarded <= String.length line_433 && (String.sub line_433 at (String.length guarded) = guarded || holds (at + 1)) in
  check "a record holding arrays checks its fields at its own depth, as the seed's city.kava.checked.js:433" (holds 0);
  same "a record holding an array" (Kava_types.check_text (Record [ ("a", Array_of Number) ]) "r")
    "($kava_is_record(r, [\"a\"]) && (Array.isArray(r.a) && r.a.every(($kava_item_1) => typeof $kava_item_1 === \"number\")))"

let () =
  same "spelling a ? (b ? c : d) : e" (expression_text "a ? (b ? c : d) : e;") "a ? (b ? c : d) : e";
  same "spelling (a+b).k = 1, its target's object bare as the Roc's" (expression_text "(a+b).k = 1;") "a + b.k = 1"

let () =
  same "test mode's call after the program" Check_texts.expects_reported "$kava_expects_reported();\n";
  same "test mode's functions" Check_texts.expect_helpers
    (String.concat "\n"
       [ "function $kava_expect(place, text, check) {"; "  let held = false;"; "  let threw = \"\";"; "  try {"; "    held = check() === true;";
         "  } catch (e) {"; "    const said = e instanceof Error ? e.message : String(e);"; "    threw = \" (it threw: \" + said + \")\";"; "  }";
         "  if (!held) {"; "    const failure = \"expect failed (\" + place + \"): \" + text + threw;";
         "    ($kava_expect.failures ??= []).push(failure);"; "  }"; "}"; "function $kava_expects_reported() {";
         "  const failures = $kava_expect.failures ?? [];"; "  for (const failure of failures) console.log(failure);";
         "  if (failures.length > 0) process.exit(1);"; "}"; "" ])

let () =
  check "a span that stops before it starts is refused"
    (match Edits.replacement (span 3 2) "x" with _ -> false | exception Invalid_argument _ -> true);
  check "near miss: an empty span is an insertion" (match Edits.replacement (span 3 3) "x" with Edits.Insert _ -> true | _ -> false);
  check "an index never moves back" (match Tokens.plus (at 3) (-1) with _ -> false | exception Invalid_argument _ -> true);
  check "near miss: plus 0 stays" ((Tokens.plus (at 3) 0 :> int) = 3);
  check "2^64's home, exclusive: under it a whole number in all its digits"
    (Kava_integers.u64_bound_as_float = 18446744073709551616.0
    && Expression_text.number_text 18446744073709549568.0 = "18446744073709549568"
    && Expression_text.number_text Kava_integers.u64_bound_as_float = "1.8446744073709552e19")

let aliases_of text = Type_aliases.scanned (tokens_of text)

let alias_refusal text = match aliases_of text with Ok _ -> "<scanned>" | Error fault -> Printf.sprintf "%d %s" (fault.at :> int) fault.why

let resolved_spelling text name =
  match aliases_of text with
  | Ok aliases -> Kava_types.spelling (Type_aliases.resolved aliases (Kava_types.Instance name))
  | Error fault -> "<refused: " ^ fault.why ^ ">"

let () =
  same "an alias names one declared after it" (resolved_spelling "type P = { at: Q };\ntype Q = i32[];\n" "P") "{ at: i32[] }";
  same "near miss: a name no alias declares is left for the class rules"
    (match aliases_of "type P = i32;" with Ok a -> Kava_types.spelling (Type_aliases.resolved a (Kava_types.Instance "C")) | Error _ -> "")
    "C";
  same "a diamond's shared alias, written out on each arm"
    (resolved_spelling "type A = { b: B, c: C };\ntype B = { d: D };\ntype C = { d: D };\ntype D = Map<string, number>;\n" "A")
    "{ b: { d: Map<string, number> }, c: { d: Map<string, number> } }";
  check "a Map's value type is resolved"
    (match aliases_of "type K = string;\ntype M = Map<string, K>;\n" with
     | Ok a -> Type_aliases.resolved a (Kava_types.Instance "M") = Kava_types.Map_of (Kava_types.Text, Kava_types.Text)
     | Error _ -> false);
  same "near miss: an alias as a Set's item is Type_syntax's refusal" (alias_refusal "type K = string;\ntype S = Set<K>;\n")
    "10 a Map's key or a Set's item is `string`, `i32` or `i64` written out, not a name (`K`), even one that aliases a string: write the type itself, or key an object by a string or an integer id";
  check "a record's fields keep their written order"
    (match aliases_of "type R = { z: number, a: N };\ntype N = i64;\n" with
     | Ok a -> Type_aliases.resolved a (Kava_types.Instance "R") = Kava_types.Record [ ("z", Kava_types.Number); ("a", Kava_types.Whole I64) ]
     | Error _ -> false);
  same "an alias that names itself, through others"
    (alias_refusal "type A = { b: B };\ntype B = C[];\ntype C = A;\n")
    "1 type: the alias `A` names itself, through `B` and `C`: an alias is exactly its definition, so it can't hold itself: write the inner type out, or declare a class for it";
  same "near miss: directly" (alias_refusal "type A = A[];")
    "1 type: the alias `A` names itself: an alias is exactly its definition, so it can't hold itself: write the inner type out, or declare a class for it";
  same "a name no type of the program, by the outermost alias" (alias_refusal "type A = B;\ntype B = { x: Nope };\n")
    "1 type: the alias `A` names `Nope`, which is no type of this program: declare `type Nope = <type>;` or `class Nope`, or name a type it declares";
  same "near miss: a class's name is a type" (alias_refusal "class Nope {}\ntype A = B;\ntype B = { x: Nope };\n") "<scanned>";
  same "an alias named as a class" (alias_refusal "type C = number;\nclass C {}\n") "1 type: `C` names both a class and an alias: rename one";
  same "an alias named as a builtin" (alias_refusal "type i32 = number;")
    "1 type: `i32` is a builtin type, so an alias can't be named it: name the alias otherwise";
  same "a second alias of one name" (alias_refusal "type A = number;\ntype A = string;\n")
    "6 type: a second alias `A`: an alias is declared once: rename this one, or delete it";
  same "no `;` after the type" (alias_refusal "type A = number\nlet x = 1;\n") "4 expected `;` to end the alias `A`: write `type A = <type>;`";
  same "the first refusal in written order wins over a later alias's" (alias_refusal "type A = Nope;\ntype B = B;\n")
    "1 type: the alias `A` names `Nope`, which is no type of this program: declare `type Nope = <type>;` or `class Nope`, or name a type it declares";
  same "a type it can't read is Type_syntax's refusal" (alias_refusal "type A = ;") "3 expected a type";
  check "an alias inside a block is not scanned"
    (match aliases_of "function f() { type A = number; }" with Ok a -> not (Type_aliases.is_declaration_start a (at 5)) | Error _ -> false);
  check "near miss: at the top level it is, at its `type`"
    (match aliases_of "let x = 1;\ntype A = number;\n" with
     | Ok a -> Type_aliases.is_declaration_start a (at 5) && not (Type_aliases.is_declaration_start a (at 6))
     | Error _ -> false);
  let tokens = tokens_of "type A = 1;\ntype in = 2;\ntype\nB = 3;\ntype C\n= 4;\n" in
  check "`type Name =` on one line starts an alias" (Type_aliases.alias_name_at tokens (at 0) = Some "A");
  check "near miss: an infix word is no alias's name" (Type_aliases.alias_name_at tokens (at 5) = None);
  check "near miss: the name on the next line" (Type_aliases.alias_name_at tokens (at 10) = None);
  check "near miss: the `=` on the next line" (Type_aliases.alias_name_at tokens (at 15) = None)

let state_of text =
  let tokens = tokens_of text in
  match Type_aliases.scanned tokens with
  | Ok aliases -> Reader_state.create ~file:"t.kava" ~text tokens aliases
  | Error _ -> failwith "the aliases refused"

let refused_why outcome = match outcome with Ok _ -> "<read>" | Error (refusal : Refusal.t) -> Printf.sprintf "%d:%d %s" refusal.position.line refusal.position.column refusal.why

let () =
  let st = state_of "a  b\n(c)" in
  same "one_line: one space where the source had space or a line" (Reader_state.one_line st { first = at 0; past = at 5 }) "a b (c)";
  same "near miss: no space where the source had none" (Reader_state.one_line st { first = at 2; past = at 5 }) "(c)";
  same "a token's spelling" (Reader_state.spelling st (at 1)) "`b`";
  same "End's spelling" (Reader_state.spelling st (at 9)) "the end of the program";
  check "before the first token is the first" ((Reader_state.previous_token st).kind = Lexer.Name "a");
  Reader_state.set_place st (at 5);
  Reader_state.advance st;
  Reader_state.advance st;
  check "End stays where it is" ((Reader_state.at st :> int) = 5 && (Reader_state.token st).kind = Lexer.End);
  check "is_closer: End, `)`, and a template's middle" (List.for_all Reader_state.is_closer Lexer.[ End; Punct ")"; Template_middle ("", { line = 1; column = 1; offset = 0; origin = Written }) ]);
  check "near miss: `(` closes nothing" (not (Reader_state.is_closer (Lexer.Punct "(")))

let () =
  let st = state_of "let x = 1;\nf(x);" in
  same "refuse_at a token" (refused_why (Reader_state.read_whole st (fun () -> Reader_state.refuse_at st (at 6) "no"))) "2:2 no";
  same "refuse_at past the end is End's place" (refused_why (Reader_state.read_whole st (fun () -> Reader_state.refuse_at st (at 99) "no"))) "2:6 no";
  same "expect_punct names what it found" (refused_why (Reader_state.read_whole st (fun () -> Reader_state.expect_punct st "(")))
    "1:1 expected `(`, found `let`";
  same "near miss: the punctuation it wants" (refused_why (Reader_state.read_whole st (fun () -> Reader_state.set_place st (at 6); Reader_state.expect_punct st "(")))
    "<read>"

let () =
  let st = state_of "a b c d" in
  let cut n = span n (n + 1) in
  Reader_state.add_edits st ~strip_cuts:[ cut 0 ] ~checked_edits:[ Edits.insertion 0 "x" ];
  Reader_state.with_code st Ghostly (fun () -> Reader_state.add_edits st ~strip_cuts:[ cut 2 ] ~checked_edits:[ Edits.insertion 2 "y" ]);
  Reader_state.with_code st Clausal (fun () -> Reader_state.add_edits st ~strip_cuts:[ cut 4 ] ~checked_edits:[ Edits.insertion 4 "z" ]);
  Reader_state.add_edits st ~strip_cuts:[ cut 6; cut 4 ] ~checked_edits:[];
  match Reader_state.read_whole st (fun () -> ()) with
  | Error _ -> check "the edits read" false
  | Ok facts ->
    check "strip cuts: ordinary code's alone, in the order given" (facts.strip_cuts = [ cut 0; cut 6; cut 4 ]);
    check "checked edits: ordinary code's and a ghost's" (facts.checked_edits = [ Edits.insertion 0 "x"; Edits.insertion 2 "y" ]);
    check "the code restored after each" (Reader_state.code st = Ordinary)

let () =
  let st = state_of "a b c" in
  let outcome = Reader_state.read_whole st (fun () -> Reader_state.with_code st Clausal (fun () -> Reader_state.refuse st "no")) in
  check "with_code restores the code after a refusal" (Result.is_error outcome && Reader_state.code st = Ordinary);
  Reader_state.add_use st ~index:(at 0) ~name:"a" ~role:Read;
  let guessed =
    Reader_state.speculating st (fun () ->
        Reader_state.set_place st (at 2);
        Reader_state.add_use st ~index:(at 1) ~name:"result" ~role:Read;
        Reader_state.open_frame st;
        Reader_state.set_olds_count st 4;
        Reader_state.with_code st Clausal (fun () -> Reader_state.refuse st "dropped"))
  in
  same "speculating gives the refusal" (refused_why guessed) "1:5 dropped";
  check "and puts the state back as it was"
    ((Reader_state.at st :> int) = 0 && Reader_state.code st = Ordinary && not (Reader_state.is_in_function st)
    && Reader_state.olds_count st = 0
    && List.length (Reader_state.building st).uses = 1
    && (Reader_state.building st).results_named = []);
  let read = Reader_state.speculating st (fun () -> Reader_state.set_place st (at 1); Reader_state.add_use st ~index:(at 1) ~name:"b" ~role:Read; 7) in
  check "near miss: a read that succeeds is put back too" (read = Ok 7 && (Reader_state.at st :> int) = 0 && List.length (Reader_state.building st).uses = 1)

let () =
  let st = state_of "result x result" in
  Reader_state.add_use st ~index:(at 0) ~name:"result" ~role:Read;
  let mark = (Reader_state.building st).uses in
  Reader_state.add_use st ~index:(at 1) ~name:"x" ~role:Assigned;
  Reader_state.with_code st Ghostly (fun () -> Reader_state.add_use st ~index:(at 2) ~name:"result" ~role:Read);
  let added = Reader_state.added_since (Reader_state.building st).uses ~mark in
  check "added_since: the uses after the mark, in order" (List.map (fun (u : Reader_facts.use) -> u.name) added = [ "x"; "result" ]);
  check "near miss: since the empty list, every one" (List.length (Reader_state.added_since (Reader_state.building st).uses ~mark:[]) = 3);
  check "a use takes the code it stands in" (match added with [ _; u ] -> u.code = Ghostly | _ -> false);
  check "the uses named `result`, apart" (List.length (Reader_state.building st).results_named = 2);
  check "a mark that isn't one fails loud"
    (match Reader_state.added_since [ 1; 2 ] ~mark:[ 3 ] with _ -> false | exception Invalid_argument _ -> true)

let () =
  let st = state_of "x" in
  let site n = { Reader_state.keyword = at n; returned = Bare; ending = Inserted_semicolon { end_offset = n }; next_token = at n } in
  Reader_state.open_frame st;
  Reader_state.add_return st (site 1);
  Reader_state.open_frame st;
  Reader_state.add_return st (site 2);
  let inner = Reader_state.close_frame st in
  Reader_state.add_return st (site 3);
  let outer = Reader_state.close_frame st in
  let keywords sites = List.map (fun (s : Reader_state.return_site) -> (s.keyword :> int)) sites in
  check "the inner frame's returns" (keywords inner = [ 2 ]);
  check "the outer frame's, in the order read" (keywords outer = [ 1; 3 ]);
  check "no frame open after both close" (not (Reader_state.is_in_function st))

let () =
  let text = "f(a) requires a > 0 {\n  ghost n = 1;\n}" in
  let st = state_of text in
  Reader_state.delete_in_both st { first = at 4; past = at 8 };
  Reader_state.set_place st (at 14);
  Reader_state.delete_ghost st (at 9);
  match Reader_state.read_whole st (fun () -> ()) with
  | Error _ -> check "the deletions read" false
  | Ok facts ->
    same "strip mode: the clause and the whole ghost" (applied text (List.map Edits.cut facts.strip_cuts)) "f(a) {\n\n}";
    same "checked mode: the clause and the ghost's word" (applied text facts.checked_edits) "f(a) {\n  n = 1;\n}"

let () =
  let st = state_of "x;\nexpect  y > 0;\n" in
  Reader_state.record st (fun b -> { b with expects = { keyword = at 2; semicolon = at 6 } :: b.expects });
  match Reader_state.read_whole st (fun () -> ()) with
  | Error _ -> check "the expect read" false
  | Ok facts -> check "an expect's span" (List.map (Reader_facts.expect_span facts) facts.expects = [ span 3 17 ])

let reader_refusal text =
  match Kava_reader.read ~file:"t.kava" text with
  | Ok _ -> "<read>"
  | Error refusal -> Printf.sprintf "%d:%d %s" refusal.position.line refusal.position.column refusal.why

let facts_of text = match Kava_reader.read ~file:"t.kava" text with Ok facts -> facts | Error refusal -> failwith ("refused: " ^ refusal.why)

let () =
  let old = "`cost O(...)` is the old spelling of a claim: write " in
  same "the old spelling, its size from `where n = e`" (reader_refusal "function f(xs) cost O(n) where n = xs.length { return 1; }")
    ("1:16 " ^ old ^ "`cost linear(xs.length)`");
  same "past another name's `m = e`, to `n`'s" (reader_refusal "function f(xs) cost O(n^2) where m = 2, n = xs.length { return 1; }")
    ("1:16 " ^ old ^ "`cost quadratic(xs.length)`");
  same "near miss: no `where`, the size is `size`" (reader_refusal "function f(xs) cost O(log n) { return 1; }")
    ("1:16 " ^ old ^ "`cost logarithmic(size)`");
  same "near miss: no `(` after `O`" (reader_refusal "function f(xs) cost O n { return 1; }") ("1:16 " ^ old ^ Reader_claims.enforced_spellings);
  same "a claim holding `*/`" (reader_refusal "function f(xs) cost linear(xs.length /* a */) { return 1; }") "1:16 a carried addition can't hold `*/`";
  same "near miss: a claim with none" (reader_refusal "function f(xs) cost linear(xs.length) { return 1; }") "<read>";
  same "a `}` that closes nothing" (reader_refusal "let x = 1;\n}") "2:1 a `}` that closes nothing"

let () =
  let drafted text = List.map (fun (draft : Reader_facts.draft) -> (Reader_facts.drafted_text draft.addition, (draft.index :> int))) (facts_of text).drafted in
  check "a function's cubic claim: one draft, at `cubic`" (drafted "function f(xs) cost cubic(xs.length) { return 1; }" = [ ("a `cost cubic(...)` claim", 6) ]);
  check "near miss: a quadratic claim is no draft" (drafted "function f(xs) cost quadratic(xs.length) { return 1; }" = []);
  check "a loop's cubic claim: the loop's draft alone, at `cost`" (drafted "let n = 1;\nwhile (n > 0) cost cubic(n) { n--; }" = [ ("a loop's `cost`", 11) ]);
  check "a loop's invariant and a typed pattern are drafts"
    (drafted "let n = 1;\nwhile (n > 0) invariant n >= 0 { n--; }\nlet [a]: number[] = [1];" = [ ("`invariant`", 11); ("a type (`: number[]`)", 24) ]);
  let facts = facts_of "let n = 1;\nwhile (n > 0) cost cubic(n) { n--; }" in
  check "a loop's claim by its `cost` word" (List.map (fun (word : Tokens.index) -> (word :> int)) facts.loop_claim_words = [ 11 ])

let () =
  let text = "function f(xs) { return 1; }\nsize f(n: i32): i32[] { return [n]; }\n" in
  let facts = facts_of text in
  same "strip mode deletes the generator whole" (applied text (List.map Edits.cut facts.strip_cuts)) "function f(xs) { return 1; }\n\n";
  check "its typed parameter's cut is dropped for the whole" (List.length facts.strip_cuts = 1);
  check "it sizes `f`" (facts.sized_functions = [ "f" ]);
  check "a checked build renames it"
    (List.exists (function Edits.Replace { text = "function $kava_size_f"; _ } -> true | _ -> false) facts.checked_edits);
  same "a second generator for one function"
    (reader_refusal "size f(n) { return [n]; }\nsize f(n) { return [n]; }")
    "2:1 a second `size` generator for `f`";
  same "a generator inside a function" (reader_refusal "function g() {\n  size f(n) { return [n]; }\n}") "2:3 a `size` generator stands at the top level"

let () =
  let facts = facts_of "class P {\n  x: i32\n  y: string;\n}" in
  check "the tree cuts as the Roc records them, one backwards"
    (List.map (fun (cut : Reader_facts.tree_cut) -> (cut.start, cut.stop)) facts.tree_cuts = [ (12, 13); (21, 18); (21, 22); (30, 31) ]);
  check "the spans skip the backwards cut" (Reader_facts.tree_cut_spans facts = [ span 12 13; span 21 22; span 30 31 ]);
  check "near miss: with a `;`, no cut is backwards"
    (let facts = facts_of "class P {\n  x: i32;\n  y: string;\n}" in
     List.length (Reader_facts.tree_cut_spans facts) = List.length facts.tree_cuts);
  same "an unclosed class" (reader_refusal "class C {\n m() {\n return 1;\n") "4:1 expected `}`, found the end of the program";
  same "near miss: closed, it reads" (reader_refusal "class C {\n m() {\n return 1;\n }\n}\n") "<read>"

let () =
  let facts = Ownership_facts.facts (facts_of "own let s = \"a\";\nown const t: string = \"b\";\nlet u = 1;\n") in
  check "an `own let` name is owned, not fixed, untyped" (Ownership_facts.owned_at facts 8 = Some { is_fixed = false; shape = None });
  check "an `own const` name is fixed, its type the declared one" (Ownership_facts.owned_at facts 27 = Some { is_fixed = true; shape = Some Kava_types.Text });
  check "near miss: a plain `let` is no owned declaration" (Ownership_facts.owned_at facts 52 = None);
  check "a bare argument is shared" (Ownership_facts.argument_hold_at facts 0 = Shared);
  let held = Ownership_facts.facts (facts_of "function f(own a, lent b) { return a; }\nf(own x, lent y);\n") in
  check "a function's holds, by its offset"
    (match Ownership_facts.parameters_at held { line = 1; column = 1; offset = 0; origin = Written } with
     | Some { holds = [ { name = "a"; hold = Owned }; { name = "b"; hold = Lent } ]; _ } -> true
     | _ -> false);
  check "near miss: no function starts at another offset" (Ownership_facts.parameters_at held { line = 1; column = 10; offset = 9; origin = Written } = None);
  check "near miss: a Desugared function at that offset has none of its facts"
    (Ownership_facts.parameters_at held { line = 1; column = 1; offset = 0; origin = Desugared } = None);
  check "two facts at one offset are kava's fault, never one hiding the other"
    (let reader = facts_of "function f(own a) { return a; }\n" in
     match Ownership_facts.facts { reader with parameter_holds = reader.parameter_holds @ reader.parameter_holds } with
     | _ -> false
     | exception Invalid_argument _ -> true);
  check "an `own` argument's hold, by its first token after the word" (Ownership_facts.argument_hold_at held 46 = Owned);
  check "a `lent` argument's" (Ownership_facts.argument_hold_at held 54 = Lent);
  check "the functions' offsets, in order" (Ownership_facts.parameter_offsets held = [ 0 ]);
  check "a pattern's parameter name is empty" (Ownership_facts.parameter_name_text Patterned = "" && Ownership_facts.parameter_name_text (Named "a") = "a")

let () =
  let binding n = Binding.nth Binding.first n in
  let tracked n status : Ownership_paths.tracked = { binding = binding n; name = Printf.sprintf "v%d" n; mode = Owned; status; owner = In_function 0; shape = None } in
  let path_of items = List.fold_left Ownership_paths.with_tracked Ownership_paths.empty_path items in
  let status_of path n = Option.map (fun (t : Ownership_paths.tracked) -> t.status) (Ownership_paths.tracked path (binding n)) in
  check "status_join: Spent and Spent keep the left's line" (Ownership_paths.status_join (Spent 1) (Spent 2) = Spent 1);
  check "status_join: Live and Spent take the right's line, maybe" (Ownership_paths.status_join Live (Spent 2) = Maybe_spent 2);
  check "status_join: Maybe_spent on the right beats Spent on the left" (Ownership_paths.status_join (Spent 1) (Maybe_spent 3) = Maybe_spent 3);
  check "near miss: Live and Live stay Live" (Ownership_paths.status_join Live Live = Live);
  let left = path_of [ tracked 0 (Spent 4); tracked 1 Live ] and right = path_of [ tracked 0 (Spent 9); tracked 2 (Spent 7) ] in
  let joined = Ownership_paths.join left right in
  check "join: spent on both is spent, the left's line" (status_of joined 0 = Some (Spent 4));
  check "join: spent on one side only is maybe spent" (status_of joined 2 = Some (Maybe_spent 7));
  check "join: live on one side, missing on the other, stays live" (status_of joined 1 = Some Live);
  check "is_same compares statuses" (Ownership_paths.is_same joined joined && not (Ownership_paths.is_same left right));
  check "near miss: is_same of one variable less is false" (not (Ownership_paths.is_same left (path_of [ tracked 0 (Spent 4) ])));
  let out = Ownership_paths.prune_out { falls = Some joined; jumps = [] } { base = binding 1; count = 2 } in
  check "prune_out drops the scope's bindings alone"
    (match out.falls with Some path -> status_of path 0 = Some (Spent 4) && status_of path 1 = None && status_of path 2 = None | None -> false);
  check "renew makes a variable live again" (status_of (Ownership_paths.renew left (binding 0)) 0 = Some Live);
  check "near miss: renew of a variable not tracked changes nothing" (Ownership_paths.is_same (Ownership_paths.renew left (binding 5)) left);
  let walk = Ownership_paths.started (Ownership_facts.facts (facts_of "")) ~classes:Ownership_classes.none ~loan_hooks:Ownership_paths.loanless_hooks ~binding_count:4 in
  let entry : Ownership_paths.flow = { path = path_of [ tracked 0 Live ]; walk } in
  let passes = ref 0 in
  let out =
    Ownership_paths.loop_out ~entry ~labels:[]
      ~pass:(fun head ->
        incr passes;
        let spent = Ownership_paths.spend head (tracked 0 Live) ~line:3 in
        { leaving_paths = [ head.path ]; back_paths = [ spent.path ]; out = { falls = Some spent.path; jumps = [] } })
  in
  check "loop_out: the head settles with the variable maybe spent"
    (match out.falls with Some path -> status_of path 0 = Some (Maybe_spent 3) | None -> false);
  check "loop_out: two passes settle it" (!passes = 2);
  check "the spends are gathered" (Ownership_paths.spent_count walk = 2);
  let walk = Ownership_paths.started (Ownership_facts.facts (facts_of "")) ~classes:Ownership_classes.none ~loan_hooks:Ownership_paths.loanless_hooks ~binding_count:4 in
  let empty_open = Ownership_paths.scope_entered walk { base = binding 2; count = 0 } in
  let inner = Ownership_paths.scope_entered empty_open { base = binding 2; count = 1 } in
  let before = Ownership_paths.spent_count inner in
  let _spent : Ownership_paths.flow = Ownership_paths.spend { path = path_of [ tracked 2 Live ]; walk = inner } (tracked 2 Live) ~line:5 in
  let nothing_out : Ownership_paths.out = { falls = None; jumps = [] } in
  check "caught_path: a variable of a scope closed at the `try` isn't the catch's, though an empty scope there shares its base"
    (status_of (Ownership_paths.caught_path ~tried:nothing_out ~flow:{ path = Ownership_paths.empty_path; walk = empty_open } ~spent_before:before) 2 = None);
  check "near miss: with its own scope open at the `try`, it is maybe spent in the catch"
    (status_of (Ownership_paths.caught_path ~tried:nothing_out ~flow:{ path = Ownership_paths.empty_path; walk = inner } ~spent_before:before) 2 = Some (Maybe_spent 5))

let handovers_outcome text =
  match Kava_reader.read ~file:"t.kava" text with
  | Error refusal -> "reader: " ^ refusal.why
  | Ok reader -> (
    match Ownership.parse_blanked reader Expects_as_code with
    | Error refusal -> "parse: " ^ refusal.why
    | Ok tree -> (
      match Ownership.found reader tree ~uses:(Global_uses.of_program tree.tree) with
      | Error refusal -> "found: " ^ refusal.why
      | Ok found ->
        let id binding = "#" ^ string_of_int (Binding.to_int binding) in
        let mode (m : Ownership_facts.held_mode) = match m with Owned -> "Owned" | Owned_const -> "Owned_const" | In_out -> "In_out" | Lent -> "Lent" in
        let owner (o : Ast.function_number option) = match o with None -> "top" | Some _ -> "function" in
        let into (i : Ownership_facts.into) =
          match i with
          | Returned -> "Returned"
          | Thrown -> "Thrown"
          | Bound (Some b) -> "Bound " ^ id b
          | Bound None -> "Bound none"
          | Unpacked -> "Unpacked"
          | Stored -> "Stored"
          | Own_argument { callee; number } ->
            Printf.sprintf "Own_argument %s %d" (match callee with Some b -> id b | None -> "none") number
          | Printed -> "Printed"
          | Captured -> "Captured"
        in
        Printf.sprintf "held [%s] handovers [%s]"
          (String.concat ", "
             (List.map (fun (h : Ownership_facts.held) -> Printf.sprintf "%s%s %s %s" h.name (id h.binding) (mode h.mode) (owner h.owner)) found.held))
          (String.concat ", "
             (List.map (fun (h : Ownership_facts.handover) -> Printf.sprintf "%s %s %s" h.name (place h.at) (into h.into)) found.handovers))))

let () =
  same "a declaration binds a handed-over owned value: Bound, to its new name"
    (handovers_outcome "own let s = \"a\";\nlet t = s;\nprint_line(`${t}`);\n") "held [s#0 Owned top] handovers [s 2:9 Bound #1]";
  same "near miss: a read of it lends it, and hands nothing over"
    (handovers_outcome "own let s = \"a\";\nlet n = s.length;\nprint_line(`${n} ${s}`);\n") "held [s#0 Owned top] handovers []";
  same "an `own` argument to a declared function: Own_argument, its callee and number; and its parameter returned"
    (handovers_outcome "function f(own x) {\n  return x;\n}\nown let s = [1];\nprint_line(`${f(own s)}`);\n")
    "held [s#1 Owned top, x#2 Owned function] handovers [x 2:10 Returned, s 5:21 Own_argument #0 0]";
  same "near miss: lent to a `lent` parameter, it is a Lent hold and no handover"
    (handovers_outcome "function f(lent x) {\n  return x.length;\n}\nown let s = [1];\nprint_line(`${f(lent s)}`);\n")
    "held [s#1 Owned top, x#2 Lent function] handovers []";
  same "a method's `own` argument: Stored, into its receiver"
    (handovers_outcome "own const q = [];\nown let v = [\"x\"];\nq.push(own v);\nprint_line(`${q.length}`);\n")
    "held [q#0 Owned_const top, v#1 Owned top] handovers [v 3:12 Stored]";
  same "near miss: a plain variable handed with `own` is spent, but holds nothing proved"
    (handovers_outcome "own const q = [];\nlet v = [\"x\"];\nq.push(own v);\nprint_line(`${q.length}`);\n")
    "held [q#0 Owned_const top] handovers []";
  same "a closure written here takes an owned value: Captured, at its function"
    (handovers_outcome "own let s = [1];\nconst g = () => s.length;\nprint_line(`${g()}`);\n") "held [s#0 Owned top] handovers [s 2:11 Captured]";
  same "near miss: a closure over a plain variable takes nothing owned"
    (handovers_outcome "let s = [1];\nconst g = () => s.length;\nprint_line(`${g()}`);\n") "held [] handovers []";
  same "a destructuring takes it apart: Unpacked"
    (handovers_outcome "own let s = [1, 2];\nconst [x, y] = s;\nprint_line(`${x} ${y}`);\n") "held [s#0 Owned top] handovers [s 2:16 Unpacked]";
  same "`lent` and `inout` parameters are holds, with no handover"
    (handovers_outcome
       "function f(lent a, inout b) {\n  b.push(a.length);\n}\nown const a = [1];\nown const b = [];\nf(lent a, inout b);\nprint_line(`${b.length}`);\n")
    "held [a#1 Owned_const top, b#2 Owned_const top, a#3 Lent function, b#4 In_out function] handovers []";
  same "a loop's body, walked until its head settles, gives its handover once"
    (handovers_outcome "own let s = \"a\";\nlet t = \"\";\nfor (let i = 0; i < 2; i++) {\n  t = s;\n  s = \"b\";\n}\nprint_line(`${t}`);\n")
    "held [s#0 Owned top] handovers [s 4:7 Bound #1]";
  same "a method's `own` parameter handed over twice is refused"
    (handovers_outcome
       "class C { constructor() { this.x = [0]; } put(own y) { this.x = y; return y; } }\nconst c = new C();\nown let v = [1];\nprint_line(`${c.put(own v)}`);\n")
    "found: `y` is spent: it was handed over at line 1";
  same "near miss: handed over once, it is the method's Owned hold, stored"
    (handovers_outcome
       "class C { constructor() { this.x = [0]; } put(own y) { this.x = y; return 1; } }\nconst c = new C();\nown let v = [1];\nprint_line(`${c.put(own v)}`);\n")
    "held [v#4 Owned top, y#6 Owned function] handovers [y 1:65 Stored, v 4:25 Stored]";
  same "a constructor's `own` parameter is handed over at `new`"
    (handovers_outcome "class C { constructor(own y) { this.x = y; } }\nown let v = [1];\nconst c = new C(own v);\nprint_line(`${c.x}`);\n")
    "held [v#3 Owned top, y#6 Owned function, y#7 Owned function] handovers [y 1:41 Stored, y 1:1 Own_argument #1 1, v 3:21 Own_argument #2 0]";
  same "near miss: a desugared receiver (`super.m`'s `this`) forwards no hold: a bare one to `inout` is refused"
    (handovers_outcome
       "function poke(inout f) { f.q = 5; return 1; }\nclass P { constructor() { this.x = 1; } m() { return 1; } }\nclass D extends P { constructor() { super(); } k() { return poke(super.m); } }\nconst d = new D();\nprint_line(`${d.k()}`);\n")
    "found: `poke` lends its parameter `f` for change, and `inout` lends only a variable: copy `super.m` to a local, write `inout` before the local, and store it back";
  same "a spread into an `own` parameter is refused at the spread"
    (handovers_outcome "function take(own y) { return y.length; }\nown let v = [1];\nconst args = [v];\nprint_line(`${take(...args)}`);\n")
    "found: `take` holds its parameter `y` (`own`), which a spread can't give: pass each argument by name";
  same "near miss: a spread into a shared parameter is given"
    (handovers_outcome "function look(y) { return y.length; }\nlet v = [1];\nconst args = [v];\nprint_line(`${look(...args)}`);\n")
    "held [] handovers []";
  same "a derived class's default constructor can't forward an `own` parameter"
    (handovers_outcome "class P { constructor(own y) { this.x = y; } }\nclass D extends P { }\nown let v = [1];\nconst d = new D(own v);\nprint_line(`${d.x}`);\n")
    "found: `P`'s constructor holds its parameter `y` (`own`), which a spread can't give: write the constructor out, each of its parameters a name (no pattern), and a derived class's own constructor handing each to `super(...)`";
  same "near miss: its own constructor forwards it to super"
    (handovers_outcome "class P { constructor(own y) { this.x = y; } }\nclass D extends P { constructor(own y) { super(own y); } }\nown let v = [1];\nconst d = new D(own v);\nprint_line(`${d.x}`);\n")
    "held [v#7 Owned top, y#10 Owned function, y#11 Owned function, y#14 Owned function, y#15 Owned function] handovers [y 1:41 Stored, y 1:1 Own_argument #1 1, y 2:52 Own_argument #1 1, y 2:1 Own_argument #5 1, v 4:21 Own_argument #6 0]";
  same "near miss: given bare, it is refused at the argument, naming the class"
    (handovers_outcome "class C { constructor(own y) { this.x = y; } }\nown let v = [1];\nconst c = new C(v);\nprint_line(`${c.x}`);\n")
    "found: `C` takes its parameter `y`: hand `v` over (`own v`)";
  same "a throw hands it out: Thrown" (handovers_outcome "own let s = [1];\nthrow s;\n") "held [s#0 Owned top] handovers [s 2:7 Thrown]";
  same "near miss: a plain value thrown is no handover" (handovers_outcome "let s = [1];\nthrow s;\n") "held [] handovers []";
  same "a pattern's default is bound to its name: Bound, not Unpacked"
    (handovers_outcome "own let s = [1];\nconst [a = s] = [];\nprint_line(`${a}`);\n") "held [s#0 Owned top] handovers [s 2:12 Bound #1]";
  same "near miss: given to a nested pattern, it is Unpacked"
    (handovers_outcome "own let s = [1];\nconst [[a] = s] = [];\nprint_line(`${a}`);\n") "held [s#0 Owned top] handovers [s 2:14 Unpacked]";
  same "handed to print_line, which keeps nothing: Printed"
    (handovers_outcome "own let s = \"a\";\nprint_line(own s);\n") "held [s#0 Owned top] handovers [s 2:16 Printed]";
  same "near miss: lent to print_line, it is no handover"
    (handovers_outcome "own let s = \"a\";\nprint_line(s);\n") "held [s#0 Owned top] handovers []";
  same "near miss: two places in the body are two handovers"
    (handovers_outcome
       "own let s = \"a\";\nlet t = \"\";\nlet u = \"\";\nfor (let i = 0; i < 2; i++) {\n  t = s;\n  s = \"b\";\n  u = s;\n  s = \"c\";\n}\nprint_line(`${t} ${u}`);\n")
    "held [s#0 Owned top] handovers [s 5:7 Bound #1, s 7:7 Bound #2]"

let () =
  same "a use of a variable spent on one way is refused"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nif (t === \"\") {\n  t = s;\n}\nprint_line(`${s} ${t}`);\n")
    "found 6:15 `s` may be spent here: it was handed over at line 4 on a way that reaches here";
  same "near miss: a new value on that way makes it live"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nif (t === \"\") {\n  t = s;\n  s = \"b\";\n}\nprint_line(`${s} ${t}`);\n")
    "moves [4:7] appends [] takes []";
  same "an owned `const` given a value is refused" (ownership_outcome "own const s = \"a\";\ns = \"b\";\nprint_line(`${s}`);\n")
    "found 2:1 `s` is an owned `const`: it can't be given a new value";
  same "near miss: an owned `let` takes one" (ownership_outcome "own let s = \"a\";\ns = \"b\";\nprint_line(`${s}`);\n") "moves [] appends [] takes []";
  same "a take of a `lent` parameter is refused"
    (ownership_outcome "function first(lent q) {\n  return q.take(0);\n}\nown const q = [[1], [2]];\nprint_line(`${first(lent q).length} ${q.length}`);\n")
    "found 2:10 `q` is lent, and `take` would change it: lend it for change instead (`inout q`)";
  same "near miss: of an `inout` one, placed by its dot and its call"
    (ownership_outcome "function first(inout q) {\n  return q.take(0);\n}\nown const q = [[1], [2]];\nprint_line(`${first(inout q).length} ${q.length}`);\n")
    "moves [] appends [] takes [2:11/2:16]";
  same "an owned argument shared with a method is refused"
    (ownership_outcome "own const queue = [];\nown let first = [\"x\"];\nqueue.push(first);\nprint_line(`${queue.length}`);\n")
    "found 3:12 `first` is owned, and this use would share it: hand it over (`own first`) or lend it (`lent first`)";
  same "near miss: handed over with `own`, it is spent there"
    (ownership_outcome "own const queue = [];\nown let first = [\"x\"];\nqueue.push(own first);\nprint_line(`${queue.length}`);\n") "moves [] appends [] takes []";
  let lent_streets loop = "type Inner = { n: i64 };\ntype Street = { to: string, inner: Inner, path: string[] };\nfunction g(s: string): i64 { return 1; }\nfunction f(lent streets: Map<string, Street[]>): i64 {\n  own const d: Map<string, i64> = new Map();\n  own const kept: Inner[] = [];\n  own const paths: string[][] = [];\n  let t: i64 = 0;\n  for (const street of streets.get(\"x\")) " ^ loop ^ "\n  return t + d.size + kept.length + paths.length;\n}\nprint_line(`${1}`);\n" in
  same "a string field of a lent Map's item, as a Map's key" (ownership_outcome (lent_streets "d.set(street.to, 1);")) "moves [] appends [] takes []";
  same "a string field of a lent Map's item, as an argument" (ownership_outcome (lent_streets "t += g(street.to);")) "moves [] appends [] takes []";
  same "near miss: a record field of it, kept by an owned array"
    (ownership_outcome (lent_streets "kept.push(street.inner);"))
    "found 9:52 `street.inner` is lent by `street`, and this use would keep it: use it in place, or hand `street` over whole";
  same "near miss: an array field of it, kept by an owned array"
    (ownership_outcome (lent_streets "paths.push(street.path);"))
    "found 9:53 `street.path` is lent by `street`, and this use would keep it: use it in place, or hand `street` over whole";
  let lent_values loop = "type Inner = { n: i64 };\ntype Street = { to: string, inner: Inner };\nfunction f(lent streets: Map<string, Street>): i64 {\n  own const d: Map<string, i64> = new Map();\n  own const kept: Inner[] = [];\n  for (const street of streets.values()) " ^ loop ^ "\n  return d.size + kept.length;\n}\nprint_line(`${1}`);\n" in
  same "a string field of a lent Map's values() item, as a Map's key" (ownership_outcome (lent_values "d.set(street.to, 1);")) "moves [] appends [] takes []";
  same "near miss: its record field, kept by an owned array"
    (ownership_outcome (lent_values "kept.push(street.inner);"))
    "found 6:52 `street.inner` is lent by `street`, and this use would keep it: use it in place, or hand `street` over whole";
  let lent_found use = "type Inner = { n: i64 };\ntype Street = { to: string, inner: Inner };\nfunction f(lent streets: Street[]): i64 {\n  own const d: Map<string, i64> = new Map();\n  own const kept: Inner[] = [];\n  " ^ use ^ "\n  return d.size + kept.length;\n}\nprint_line(`${1}`);\n" in
  same "a string field of a lent array's find, as a Map's key"
    (ownership_outcome (lent_found "d.set(streets.find((s) => s.to === \"x\").to, 1);")) "moves [] appends [] takes []";
  same "near miss: its record field, kept by an owned array"
    (ownership_outcome (lent_found "kept.push(streets.find((s) => s.to === \"x\").inner);"))
    "found 6:13 `streets.inner` is lent by `streets`, which is lent, and this use would keep it: use it in place";
  same "an owned Map's entry's key kept" (ownership_outcome "own const m: Map<string, number[]> = new Map();\nlet last = \"\";\nfor (const [key, row] of m) last = key;\nprint_line(`${last} ${m.size}`);\n") "moves [] appends [] takes []";
  same "near miss: its value, an array, kept"
    (ownership_outcome "own const m: Map<string, number[]> = new Map();\nlet last: number[] = [];\nfor (const [key, row] of m) last = row;\nprint_line(`${last} ${m.size}`);\n")
    "found 3:36 `row` is an item lent by `m`, and this use would keep it: use it in place, or take it out of `m` (`m.take(...)`)";
  same "an owned Map of numbers' value kept" (ownership_outcome "own const m: Map<string, number> = new Map();\nlet last = 0;\nfor (const [key, n] of m) last = n;\nprint_line(`${last} ${m.size}`);\n") "moves [] appends [] takes []";
  same "a string got from an owned Map is a value" (ownership_outcome "own const m: Map<string, string> = new Map();\nm.set(\"a\", \"b\");\nconst s = m.get(\"a\");\nprint_line(`${s} ${m.size}`);\n") "moves [] appends [] takes []";
  same "near miss: an array got from an owned Map is lent by it"
    (ownership_outcome "own const m: Map<string, string[]> = new Map();\nm.set(\"a\", []);\nconst s = m.get(\"a\");\nprint_line(`${s} ${m.size}`);\n")
    "found 3:11 `m.get(...)` is lent by `m`, and this use would keep it: use it in place, or take it out (`m.take(k)`)";
  same "an outer owned name given a new value inside a function is refused"
    (ownership_outcome "own let a: number[] = [1];\nown let b: number[] = [2];\nfunction swap(): void {\n  const t = a.length;\n  a = [t];\n}\nswap();\nprint_line(`${a.length} ${b.length}`);\n")
    "found 5:3 wrong: `a` is owned by the code around this function, and a function changes nothing it didn't create: give it a new value there, from this function's result (`): own T`), or lend it for change (`inout`) and change it in place";
  same "near miss: an outer owned string appended inside a closure (a value)"
    (ownership_outcome "own let s = \"\";\nconst add = () => {\n  s += \"b\";\n  return s.length;\n};\nprint_line(`${add()}`);\n")
    "moves [] appends [] takes []";
  same "near miss: the new value made by the function and given there"
    (ownership_outcome "own let a: number[] = [1];\nfunction made(): own number[] {\n  own const t: number[] = [a.length];\n  return t;\n}\na = made();\nprint_line(`${a.length}`);\n")
    "moves [4:10] appends [] takes []";
  let consumer body = "type R = { n: number };\nfunction consume(own xs: R[]): number {\n  return toNumber(xs.length);\n}\nfunction main(): void {\n  own const xs: R[] = [{ n: 1 }, { n: 2 }];\n  let t: number = 0;\n" ^ body ^ "\n  print_line(`${t}`);\n}\nmain();\n" in
  same "an owned root handed over inside its walk is refused"
    (ownership_outcome (consumer "  for (const x of xs) {\n    t = t + x.n;\n    if (t > 1) t = t + consume(own xs);\n  }"))
    "found 10:36 `xs` may be spent here: it was handed over at line 10 on a way that reaches here";
  same "an owned root lent for change inside a walk of its part is refused"
    (ownership_outcome
       "type R = { n: number };\ntype S = { players: R[] };\nfunction cleared(inout s: S): void {\n  s.players = [];\n}\nfunction main(): void {\n  own const s: S = { players: [{ n: 1 }, { n: 2 }] };\n  let t: number = 0;\n  for (const p of s.players) {\n    t = t + p.n;\n    cleared(inout s);\n  }\n  print_line(`${t}`);\n}\nmain();\n")
    "found 11:19 wrong: `inout s` hands `s` over or lends it for change while a loop walks `s.players`, which would free or change what the loop still walks: do it after the loop";
  same "near miss: handed over after the loop"
    (ownership_outcome (consumer "  for (const x of xs) t = t + x.n;\n  t = t + consume(own xs);"))
    "moves [] appends [] takes []";
  let walker body =
    "type R = { n: number, parts: number[] };\ntype S = { players: R[], spare: R[] };\nfunction main(): void {\n  own const s: S = { players: [{ n: 1, parts: [1] }], spare: [] };\n  own const xs: number[][] = [[1, 2], [3]];\n  own const m: Map<string, number[]> = new Map();\n  let t: number = 0;\n"
    ^ body ^ "\n  print_line(`${t} ${s.players.length} ${xs.length} ${m.size}`);\n}\nmain();\n"
  in
  same "a walked record field given a new value in its walk is refused"
    (ownership_outcome (walker "  for (const p of s.players) {\n    t = t + p.n;\n    s.players = [];\n  }"))
    "found 10:5 wrong: this assignment drops what a loop walks, `s.players`, which would free it while the loop still walks it: do it after the loop";
  same "a walked item given a new value in its walk is refused"
    (ownership_outcome (walker "  for (const v of xs[0]) {\n    t = t + v;\n    xs[0] = [9];\n  }"))
    "found 10:5 wrong: this assignment drops what a loop walks, `xs[0]`, which would free it while the loop still walks it: do it after the loop";
  same "a walked Map value set over in its walk is refused"
    (ownership_outcome (walker "  for (const v of m.get(\"a\")) {\n    t = t + v;\n    m.set(\"a\", [9]);\n  }"))
    "found 10:6 wrong: `set` drops what a loop walks, `m.get(\"a\")`, which would free it while the loop still walks it: do it after the loop";
  same "near miss: a field beside the walked one given a new value"
    (ownership_outcome (walker "  for (const p of s.players) {\n    t = t + p.n;\n    s.spare = [];\n  }"))
    "moves [] appends [] takes []";
  same "near miss: an item of the walked array given a new value"
    (ownership_outcome (walker "  for (const v of xs) {\n    t = t + v.length;\n    xs[1] = [9];\n  }"))
    "moves [] appends [] takes []";
  same "`own let` of two names is refused" (ownership_outcome "own let a = \"x\", b = \"y\";\nprint_line(`${a} ${b}`);\n")
    "found 1:9 `own let` and `own const` declare one name";
  same "near miss: one name each" (ownership_outcome "own let a = \"x\";\nown let b = \"y\";\nprint_line(`${a} ${b}`);\n") "moves [] appends [] takes []";
  same "an owned String(n)'s character is a value" (ownership_outcome "own let s = String(1);\nconst c = s[0];\ns = \"b\";\nprint_line(`${c}`);\n") "moves [] appends [] takes []";
  same "an owned typeof answer's character is a value" (ownership_outcome "own let s = typeof 1;\nconst c = s[0];\ns = \"b\";\nprint_line(`${c}`);\n") "moves [] appends [] takes []";
  same "near miss: an owned name nothing types lends its item" (ownership_outcome "const n = 1;\nown let s = \"\" + n;\nconst c = s[0];\ns = \"b\";\nprint_line(`${c}`);\n") 
    "found 3:11 `s[...]` is lent by `s`, and this use would keep it: use it in place, or take it out (`s.take(i)`)";
  same "appends: `s = s + x` at its `s` and `+`; `s += x` at the target"
    (ownership_outcome "own let s = \"\";\ns = s   +   \"a\";\n  s    +=   \"b\";\nprint_line(`${s}`);\n") "moves [] appends [2:5+2:9,3:3+3:3] takes []";
  same "a hand-over in a loop's body, used on the next pass, is refused"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nfor (let i = 0; i < 2; i++) {\n  t = s;\n}\nprint_line(`${t}`);\n")
    "found 4:7 `s` may be spent here: it was handed over at line 4 on a way that reaches here";
  same "near miss: given a new value in the body, it is live again"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nfor (let i = 0; i < 2; i++) {\n  t = s;\n  s = \"b\";\n}\nprint_line(`${t}`);\n")
    "moves [4:7] appends [] takes []";
  same "an `expect` holding a take is refused"
    (ownership_outcome "own const m = new Map([[\"a\", [1]]]);\nexpect m.take(\"a\").length === 1;\nprint_line(`${m.size}`);\n")
    "expects 2:9 an `expect` only reads, so it can't hold `.take(...)`, which changes what it is called on";
  same "near miss: an `expect` reading the map"
    (ownership_outcome "own const m = new Map([[\"a\", [1]]]);\nexpect m.get(\"a\").length === 1;\nprint_line(`${m.size}`);\n") "moves [] appends [] takes []";
  let expecting claim = ownership_outcome ("const q = [1];\nconst k = \"at\";\nexpect " ^ claim ^ ";\nprint_line(`${q.length}`);\n") in
  let refused at what = Printf.sprintf "expects 3:%d an `expect` only reads, so it can't hold %s" at what in
  let push = "`.push(...)`, which changes what it is called on" in
  same "an `expect` holding `q.push?.(2)` is refused" (expecting "q.push?.(2) === 2") (refused 9 push);
  same "an `expect` holding `q[\"push\"](2)` is refused" (expecting "q[\"push\"](2) === 2") (refused 9 push);
  same "an `expect` holding `q?.[\"push\"](2)` is refused" (expecting "q?.[\"push\"](2) === 2") (refused 9 push);
  same "an `expect` holding `(q.push)(2)` is refused" (expecting "(q.push)(2) === 2") (refused 10 push);
  same "an `expect` holding `q.push(2)` is refused, as the Roc refuses it" (expecting "q.push(2) === 2") (refused 9 push);
  same "an `expect` holding a call by a computed key is refused" (expecting "q[k](0) === 1")
    (refused 9 "a method called by a computed key (`[...](...)`), which may change what it is called on");
  same "near miss: `q.at?.(0)` only reads" (expecting "q.at?.(0) === 1") "moves [] appends [] takes []";
  same "near miss: `q[\"at\"](0)` only reads" (expecting "q[\"at\"](0) === 1") "moves [] appends [] takes []";
  same "near miss: an item by a computed key, not called, only reads" (expecting "q[0] === 1") "moves [] appends [] takes []";
  same "near miss: a changing method read, not called, only reads" (expecting "q.push !== undefined") "moves [] appends [] takes []";
  same "near miss: a changing method called outside the `expect` is the program's own"
    (ownership_outcome "const q = [1];\nq.push?.(2);\nexpect q[\"at\"](0) === 1;\nprint_line(`${q.length}`);\n") "moves [] appends [] takes []";
  check "the blanked text keeps every byte's place"
    (match Kava_reader.read ~file:"t.kava" "own let s = \"a\";\nprint_line(`${s}`);\n" with
     | Ok reader -> Ownership.blanked_text reader Expects_as_code = "    let s = \"a\";\nprint_line(`${s}`);\n"
     | Error _ -> false)

let () =
  same "a spread of an owned container of arrays is refused"
    (ownership_outcome "own const xs = [[1]];\nconst ys = [...xs];\nprint_line(`${ys.length}`);\n")
    "found 2:16 `...xs` copies `xs`'s items into another value, which would share them: hand `xs` over whole, or take each item out (`xs.take(...)`)";
  same "near miss: of an owned container typed as numbers, it copies values"
    (ownership_outcome "own const xs: number[] = [1, 2];\nconst ys = [...xs];\nprint_line(`${ys.length}`);\n") "moves [] appends [] takes []";
  same "a callback over an owned container's items not written in place is refused"
    (ownership_outcome "own const xs = [[1]];\nfunction f(x) { return x.length; }\nprint_line(`${xs.map(f).length}`);\n")
    "found 3:22 `xs.map`'s callback must be written in place, so its use of each item can be held: write `xs.map((item) => ...)`";
  same "near miss: written in place"
    (ownership_outcome "own const xs = [[1]];\nprint_line(`${xs.map((x) => x.length).length}`);\n") "moves [] appends [] takes []";
  same "a closure taking a `lent` parameter is refused"
    (ownership_outcome "function g(lent q) {\n  const h = () => q.length;\n  return h();\n}\nconst q = [1];\nprint_line(`${g(lent q)}`);\n")
    "found 2:19 `q` is lent, and a closure can't take a loan";
  same "near miss: the function reads it itself"
    (ownership_outcome "function g(lent q) {\n  return q.length;\n}\nconst q = [1];\nprint_line(`${g(lent q)}`);\n") "moves [] appends [] takes []";
  same "a variable lent for change and used again in the call is refused"
    (ownership_outcome "function g(inout a, b) {\n  a.push(b.length);\n}\nlet s = [1];\ng(inout s, s);\nprint_line(`${s}`);\n")
    "found 5:9 `s` is lent for change in this call, and used in it again";
  same "near miss: another value beside it"
    (ownership_outcome "function g(inout a, b) {\n  a.push(b.length);\n}\nlet s = [1];\ng(inout s, [2]);\nprint_line(`${s}`);\n") "moves [] appends [] takes []";
  same "a method named `take` is refused"
    (ownership_outcome "const o = { take: function () { return 1; } };\nprint_line(`${o.take()}`);\n")
    "found 1:19 `take` is kava's: it moves an item out of a Map or an Array, so a method can't be named `take`: name it otherwise";
  same "near miss: a method named otherwise"
    (ownership_outcome "const o = { took: function () { return 1; } };\nprint_line(`${o.took()}`);\n") "moves [] appends [] takes []";
  same "a `take` called by `?.()` is refused"
    (ownership_outcome "own const m = new Map([[\"a\", [1]]]);\nprint_line(`${m.take?.(\"a\")}`);\n") "found 2:16 a `take` is called with its arguments at once: write `m.take(k)`";
  same "near miss: called with its arguments at once"
    (ownership_outcome "own const m = new Map([[\"a\", [1]]]);\nprint_line(`${m.take(\"a\")}`);\n") "moves [] appends [] takes [2:16/2:21]";
  same "a variable handed over in a `try` is maybe spent in its `catch`"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\ntry {\n  t = s;\n  throw new Error(\"x\");\n} catch (e) {\n  print_line(`${s}`);\n}\n")
    "found 7:17 `s` may be spent here: it was handed over at line 4 on a way that reaches here";
  same "near miss: given a new value in the `catch` first"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\ntry {\n  t = s;\n  throw new Error(\"x\");\n} catch (e) {\n  s = \"b\";\n  print_line(`${s}`);\n}\n") "moves [4:7] appends [] takes []";
  same "a hand-over falling through to the next case is maybe spent there"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nconst k = 1;\nswitch (k) {\n  case 1:\n    t = s;\n  case 2:\n    print_line(`${s}`);\n    break;\n}\n")
    "found 8:19 `s` may be spent here: it was handed over at line 6 on a way that reaches here";
  same "near miss: a `break` ends the case"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nconst k = 1;\nswitch (k) {\n  case 1:\n    t = s;\n    break;\n  case 2:\n    print_line(`${s}`);\n    break;\n}\n") "moves [6:9] appends [] takes []";
  same "a labelled `break` carries its path out of the outer loop"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nouter: for (let i = 0; i < 2; i++) {\n  for (let j = 0; j < 2; j++) {\n    t = s;\n    break outer;\n  }\n}\nprint_line(`${s}`);\n")
    "found 9:15 `s` may be spent here: it was handed over at line 5 on a way that reaches here";
  same "near miss: a plain `break` carries it to the outer loop's next pass"
    (ownership_outcome "own let s = \"a\";\nlet t = \"\";\nouter: for (let i = 0; i < 2; i++) {\n  for (let j = 0; j < 2; j++) {\n    t = s;\n    break;\n  }\n}\nprint_line(`${s}`);\n")
    "found 5:9 `s` may be spent here: it was handed over at line 5 on a way that reaches here"

let linked ~start ~link ~finish links =
  let text = Buffer.create (links * String.length link + 200) in
  Buffer.add_string text start;
  for _ = 1 to links do
    Buffer.add_string text link
  done;
  Buffer.add_string text finish;
  Buffer.contents text

let ownership_input text =
  match Kava_reader.read ~file:"t.kava" text with
  | Error refusal -> failwith ("the reader refused a growth program: " ^ refusal.why)
  | Ok reader -> (
    match Ownership.parse_blanked reader Expects_as_code with
    | Ok tree -> (reader, tree)
    | Error refusal -> failwith ("the parse refused a growth program: " ^ refusal.why))

let found_words text =
  let reader, tree = ownership_input text in
  let uses = Global_uses.of_program tree.tree in
  let before = Gc.minor_words () in
  let _ : (Ownership_facts.found, Refusal.t) result = Ownership.found reader tree ~uses in
  Gc.minor_words () -. before

let words_ratio_bound = 5.0

let () =
  let parts = linked ~start:"own const xs = [[1], [2]];\nconsole.log(xs" ~link:".toReversed()" ~finish:".length);\n" in
  same "a chain of item-giving methods walks whole" (ownership_outcome (parts 3)) "moves [] appends [] takes []";
  let ratio = found_words (parts 2000) /. found_words (parts 500) in
  check (Printf.sprintf "a chain of item-giving methods grows linearly: words ratio %.2f at 500 against 2000 links (bound %.1f)" ratio words_ratio_bound)
    (ratio <= words_ratio_bound);
  let owned_and_ifs n =
    let text = Buffer.create (n * 64) in
    for i = 0 to n - 1 do
      Buffer.add_string text (Printf.sprintf "own const a%d = [%d];\n" i i)
    done;
    Buffer.add_string text "let c = 0;\n";
    for i = 0 to n - 1 do
      Buffer.add_string text (Printf.sprintf "if (c > %d) {\n  c = 1;\n} else {\n  c = 2;\n}\n" i)
    done;
    Buffer.add_string text "print_line(`${c}`);\n";
    Buffer.contents text
  in
  same "owned variables and `if`s walk whole" (ownership_outcome (owned_and_ifs 3)) "moves [] appends [] takes []";
  let ratio = found_words (owned_and_ifs 2000) /. found_words (owned_and_ifs 500) in
  check (Printf.sprintf "joins of N owned variables at N `if`s grow linearly: words ratio %.2f at 500 against 2000 (bound %.1f)" ratio words_ratio_bound)
    (ratio <= words_ratio_bound);
  let inout_chain n =
    let text = Buffer.create (n * 48) in
    for i = 0 to n - 1 do
      Buffer.add_string text (Printf.sprintf "let q%d = [%d];\n" i i)
    done;
    Buffer.add_string text "let t = [0];\nt";
    for i = 0 to n - 1 do
      Buffer.add_string text (Printf.sprintf ".f(inout q%d)" i)
    done;
    Buffer.add_string text ";\n";
    Buffer.contents text
  in
  same "a chain of calls each lending its own variable for change walks whole" (ownership_outcome (inout_chain 3)) "moves [] appends [] takes []";
  same "near miss: a variable lent for change in a chain that names it below is refused"
    (ownership_outcome "let q = [1];\nlet t = [0];\nt.f(q).f(inout q);\n") "found 3:16 `q` is lent for change in this call, and used in it again";
  let ratio = found_words (inout_chain 2000) /. found_words (inout_chain 500) in
  check (Printf.sprintf "a chain of `inout` calls grows linearly: words ratio %.2f at 500 against 2000 links (bound %.1f)" ratio words_ratio_bound)
    (ratio <= words_ratio_bound)

let fault_text outcome = match outcome with Ok () -> "<held>" | Error why -> why

let () =
  same "`Math`'s members, in the cost table's order" (String.concat " " Builtin_table.math_members)
    "floor ceil round trunc abs sign sqrt min max random fround imul PI E";
  check "near miss: `pow` has a signature but is no member of `Math`'s allow-list"
    (Builtin_table.signature (Of_math "pow") = Some [ Number; Number ] && not (List.mem "pow" Builtin_table.math_members));
  check "the cost table names `includes`" (Builtin_table.cost_measure Array "includes" <> None);
  check "near miss: `flatMap` has a signature and no cost" (Builtin_table.cost_measure Array "flatMap" = None && Builtin_table.signature (Of_array "flatMap") = Some [ Passed ]);
  check "a Map's `get` costs one" (Builtin_table.cost_measure Map "get" = Some One);
  check "near miss: an array's `get` is no builtin" (Builtin_table.cost_measure Array "get" = None && Builtin_table.signature (Of_array "get") = None);
  check "a string's `at` takes an index" (Builtin_table.signature (Of_text "at") = Some [ Index ]);
  check "near miss: an array's `at` is costed but has no signature" (Builtin_table.signature (Of_array "at") = None && Builtin_table.cost_measure Array "at" = Some One);
  check "every other member of `Math` takes one number" (Builtin_table.signature (Of_math "cos") = Some [ Number ]);
  check "near miss: a global of that name is unlisted" (Builtin_table.signature (Of_global "cos") = None);
  check "kava's search takes two texts and an index" (Builtin_table.signature (Of_global "indexOfFrom") = Some [ Text; Text; Index ])

let () =
  let given ?(spread = false) count receiver : Coercions.call_given = { argument_count = count; has_spread = spread; receiver } in
  same "a string's `slice` given one argument is refused, its fix naming the receiver"
    (fault_text (Coercions.arity_fault (Of_text "slice") (given 1 (Spelled "s"))))
    "arity: `a string's slice` takes exactly 2 arguments, and is given 1: pass both ends, `slice(start, s.length)`";
  same "near miss: given two" (fault_text (Coercions.arity_fault (Of_text "slice") (given 2 (Spelled "s")))) "<held>";
  same "a spread is refused whatever it passes" (fault_text (Coercions.arity_fault (Of_math "max") (given ~spread:true 2 Unspelled)))
    "arity: `Math.max` takes exactly 2 arguments, and a spread passes any number: compare two at a time, `Math.max(a, Math.max(b, c))`";
  same "an array's `pop` given one: no arguments, call it with none" (fault_text (Coercions.arity_fault (Of_array "pop") (given 1 Unspelled)))
    "arity: `an array's pop` takes no arguments, and is given 1: call it with none";
  same "an unspelled array's `slice` names it `xs`" (fault_text (Coercions.arity_fault (Of_array "slice") (given 3 Unspelled)))
    "arity: `an array's slice` takes exactly 2 arguments, and is given 3: pass both ends, `slice(start, xs.length)`, or copy with `[...xs]`";
  same "near miss: a builtin the table doesn't name is never held" (fault_text (Coercions.arity_fault (Of_array "flat") (given 5 Unspelled))) "<held>";
  same "a name an array and a string share, held by the shared arity"
    (fault_text (Coercions.method_arity_fault "slice" (given 1 (Spelled "v"))))
    "arity: `an array's or a string's slice` takes exactly 2 arguments, and is given 1: pass both ends, `slice(start, v.length)`, or copy an array with `[...v]`";
  same "a name only a string has, held by the string's" (fault_text (Coercions.method_arity_fault "padStart" (given 1 Unspelled)))
    "arity: `a string's padStart` takes exactly 2 arguments, and is given 1: pass the width and the fill, `padStart(n, \" \")`";
  same "a shared name with no fix of its own gives both fixes when they differ"
    (fault_text (Coercions.method_arity_fault "lastIndexOf" (given 2 (Spelled "w"))))
    "arity: `an array's or a string's lastIndexOf` takes exactly 1 argument, and is given 2: for an array, search back from a position with a loop; for a string, search back with `w.slice(0, from + t.length).lastIndexOf(t)`";
  same "near miss: a name neither has is never held" (fault_text (Coercions.method_arity_fault "flat" (given 9 Unspelled))) "<held>"

let () =
  let parameters_text outcome = match outcome with Ok rules -> string_of_int (List.length rules) | Error why -> why in
  same "a timer is refused in typed code" (parameters_text (Coercions.parameters (Of_global "setTimeout") 2))
    "`setTimeout`: timers run only in the playground, not in typed Kava: run the work in order (a loop) instead";
  same "`localeCompare` is refused for its collation" (parameters_text (Coercions.parameters (Of_text "localeCompare") 1))
    "`localeCompare` orders by the locale's collation, which the compiled backends don't have: compare the strings' code units, `a < b ? -1 : a > b ? 1 : 0`";
  same "an unlisted builtin is refused" (parameters_text (Coercions.parameters (Of_array "flat") 0))
    "kava doesn't know `an array's flat`'s types yet: write what it does with the built-ins it knows, or out of typed code";
  same "near miss: a listed one gives its first parameters" (parameters_text (Coercions.parameters (Of_text "padEnd") 1)) "1";
  let spelled (s : Coercions.spelling) = match s with Spelled text -> text | Unspelled -> "<unspelled>" in
  same "a short plain string literal is spelled" (spelled (Coercions.receiver_spelled (Text "abcdefghijkl"))) "\"abcdefghijkl\"";
  same "near miss: thirteen bytes are not" (spelled (Coercions.receiver_spelled (Text "abcdefghijklm"))) "<unspelled>";
  same "near miss: a quote is not" (spelled (Coercions.receiver_spelled (Text "a\"b"))) "<unspelled>";
  let operand evidence text : Coercions.operand = { evidence; text = (fun () -> text) } in
  same "an array joined to a string is refused" (fault_text (Coercions.check_operands Concatenated [ operand (Shaped (Array_of Number)) "xs" ]))
    "`xs` is joined to a string by `+`, which converts it to text, but it is an array: write `.join(\",\")` of it, or the one item you mean";
  same "near miss: a string is taken" (fault_text (Coercions.check_operands Concatenated [ operand (Shaped Text) "s" ])) "<held>";
  same "a comparison with a side of no proved type names it" (fault_text (Coercions.check_operands Compared [ operand Literal "1"; operand Unproved "x" ]))
    "`1` and `x` are compared, but `x` has no proved type: annotate where it comes from with its type";
  same "near miss: two numbers are compared" (fault_text (Coercions.check_operands Compared [ operand Literal "1"; operand (Shaped (Whole I32)) "x" ])) "<held>";
  same "a number as an index is refused" (fault_text (Coercions.check_operands (Argument Index) [ operand (Shaped Number) "n" ]))
    "`n` is a built-in's index or count, an i32 or an i64, but it is a number, which may hold a fraction: convert it, `toI64(...)`";
  same "near miss: an i64 index is taken" (fault_text (Coercions.check_operands (Argument Index) [ operand (Shaped (Whole I64)) "n" ])) "<held>"

let () =
  let total claim = "function total(n: i64): i64 cost linear(" ^ claim ^ ") {\n  return n;\n}\nsize total(n) {\n  return [n];\n}\nprint_line(`${total(2)}`);\n" in
  same "a claim measuring a number's length is refused" (found_of_outcome (total "n.length"))
    "claims 1:29 cost: the claim measures `n.length`, but `n` is i64, a number, which has no length: claim the number itself, `n`";
  same "near miss: claiming the number itself" (found_of_outcome (total "n")) "found";
  same "a claim naming no parameter is refused" (found_of_outcome (total "m"))
    "claims 1:29 cost: the claim's size names `m`, which is no parameter of `total`: a claim's size comes from its function's typed parameters alone: pass `m` as a typed parameter, `m: i64`, and claim it there";
  same "a difference's smaller side must be a number"
    (found_of_outcome "function total(n: i64, k: i64[]): i64 cost linear(n - k) {\n  return n;\n}\nsize total(n) {\n  return [n, [n]];\n}\nprint_line(`${total(2, [1])}`);\n")
    "claims 1:39 cost: the claim subtracts `k`, but `k` is i64[]: a difference's smaller side is a number its `requires` bounds: take it as a number parameter, `k: i64`";
  same "a claim with no `size` generator is refused" (found_of_outcome "function total(n: i64): i64 cost linear(n) {\n  return n;\n}\nprint_line(`${total(2)}`);\n")
    "claims 1:29 a `cost` claim on `total`, which has no `size` generator, isn't enforced yet, so a program can't use it";
  let loop = "for (const x of [1]) cost constant {\n}\n" in
  same "an unbuilt addition drafted before the claim is refused first, at the claims step" (found_of_outcome (loop ^ total "n.length"))
    "claims 1:22 a loop's `cost` isn't enforced yet, so a program can't use it";
  same "near miss: drafted after it, the claim's own fault comes first" (found_of_outcome (total "n.length" ^ loop))
    "claims 1:29 cost: the claim measures `n.length`, but `n` is i64, a number, which has no length: claim the number itself, `n`";
  same "a claim on an arrow isn't enforced yet" (found_of_outcome "const f = (n: i64): i64 cost linear(n) => n;\nprint_line(`${f(1)}`);\n")
    "claims 1:25 a `cost` claim on an arrow function isn't enforced yet, so a program can't use it"

let () =
  let ghostly body = "let balance = 10;\nghost let audited = 0;\nghost { " ^ body ^ " }\nprint_line(`${balance}`);\n" in
  same "a ghost writing an ordinary variable is refused" (found_of_outcome (ghostly "balance = 0;")) "ghosts 3:9 a ghost may not write `balance`, which is no ghost";
  same "near miss: a ghost writing a ghost" (found_of_outcome (ghostly "audited = 1;")) "found";
  same "ordinary code reading a ghost is refused" (found_of_outcome "ghost let total = 0;\nprint_line(`${total}`);\n")
    "ghosts 2:15 ordinary code may not read or write the ghost `total`";
  same "near miss: a ghost reading it" (found_of_outcome "ghost let total = 0;\nghost { total = total + 1; }\nprint_line(`${1}`);\n") "found";
  same "ordinary code declaring a ghost's name is refused" (found_of_outcome "ghost let seen = 0;\nfunction f() {\n  let seen = 1;\n  return seen;\n}\nprint_line(`${f()}`);\n")
    "ghosts 3:7 `seen` is a ghost's name, and ordinary code may not declare it"

let () =
  same "a parameter's default is refused" (found_of_outcome "function f(a = 1) {\n  return a;\n}\nprint_line(`${f(2)}`);\n")
    "defaults 1:12 defaults: `f`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "near miss: no default" (found_of_outcome "function f(a) {\n  return a;\n}\nprint_line(`${f(2)}`);\n") "found";
  same "a constructor's parameter's default names its class"
    (found_of_outcome "class C {\n  constructor(a = 1) {\n    this.a = a;\n  }\n}\nprint_line(`${new C(2).a}`);\n")
    "defaults 2:15 defaults: class `C`'s constructor's parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "an arrow given a name by its declaration is named so" (found_of_outcome "const g = (a = 1) => a;\nprint_line(`${g(2)}`);\n")
    "defaults 1:12 defaults: `g`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "an arrow written in place names no function" (found_of_outcome "print_line(`${[1].map((a = 1) => a)}`);\n")
    "defaults 1:24 defaults: a function's parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "an arrow's default inside a constructor is the arrow's, not the constructor's (the Roc names it the constructor's)"
    (found_of_outcome "class C {\n  constructor() {\n    this.a = [2].map((a = 1) => a);\n  }\n}\nprint_line(`${new C().a}`);\n")
    "defaults 3:23 defaults: a function's parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "near miss: the constructor's own parameter's default is the constructor's, with a callback in its body"
    (found_of_outcome "class C {\n  constructor(b = 2) {\n    this.a = [2].map((a) => a);\n  }\n}\nprint_line(`${new C().a}`);\n")
    "defaults 2:15 defaults: class `C`'s constructor's parameter `b` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";

  same "a pattern's default that is no literal is refused" (found_of_outcome "function f() {\n  return 1;\n}\nconst [a = f()] = [1];\nprint_line(`${a}`);\n")
    "defaults 4:8 defaults: this default value is no literal, and a pattern's default is a literal (a number, a string, a boolean, `null` or `undefined`) or nothing: read the item, then test it: `const v = a === undefined ? d : a`";
  same "near miss: a literal default, a negative number" (found_of_outcome "const [a = -1] = [1];\nprint_line(`${a}`);\n") "found";
  let members = "`floor`, `ceil`, `round`, `trunc`, `abs`, `sign`, `sqrt`, `min`, `max`, `random`, `fround`, `imul`, `PI`, `E`" in
  let math what = Printf.sprintf "math: %s, which are %s: `**` is the integer power, and a power of numbers is `math_pow` from kava/lib/math.kava" what members in
  let library name library_name note =
    Printf.sprintf
      "math: `Math.%s` is not in kava: its digits differ between engines; use `%s` from kava/lib/math.kava, which gives the same digits on every target%s: kava has no modules yet, so put the library's text in front of the program's, as the canvas scenes' `.program` files do"
      name library_name note
  in
  same "`Math.pow` is refused, naming the library's" (found_of_outcome "print_line(`${Math.pow(2, 3)}`);\n") ("math 1:15 " ^ library "pow" "math_pow" " (`**` is the integer power)");
  same "`Math.sin` is refused, naming the library's" (found_of_outcome "print_line(`${Math.sin(1)}`);\n") ("math 1:15 " ^ library "sin" "math_sin" "");
  same "`Math.atan2` is refused, naming the library's" (found_of_outcome "print_line(`${Math.atan2(1, 2)}`);\n") ("math 1:15 " ^ library "atan2" "math_atan2" "");
  same "near miss: `Math.hypot`, which the library lacks, is refused as no member" (found_of_outcome "print_line(`${Math.hypot(3, 4)}`);\n")
    ("math 1:15 " ^ math "`Math.hypot` isn't one of kava's `Math` members");
  same "near miss: `Math.asin`, which the library lacks, is refused as no member" (found_of_outcome "print_line(`${Math.asin(1)}`);\n")
    ("math 1:15 " ^ math "`Math.asin` isn't one of kava's `Math` members");
  same "near miss: `Math.floor`" (found_of_outcome "print_line(`${Math.floor(2.5)}`);\n") "found";
  same "`Math` read as a value is refused" (found_of_outcome "const m = Math;\nprint_line(`${m.floor(1)}`);\n") ("math 1:11 " ^ math "`Math` is read only as a member, `Math.<name>`");
  same "near miss: a program's own `Math` is no global's" (found_of_outcome "const Math = { pow: 1 };\nprint_line(`${Math.pow}`);\n") "found";
  same "`indexOfFrom` used as a value is refused" (found_of_outcome "const f = indexOfFrom;\nprint_line(`${f}`);\n")
    "calls-only 1:11 search: `indexOfFrom` is kava's own search from a position, written only as a call, `indexOfFrom(s, t, start)`: call it where the search is made";
  same "near miss: called" (found_of_outcome "print_line(`${indexOfFrom(\"ab\", \"b\", 0)}`);\n") "found";
  same "near miss: an object's own `indexOfFrom` property" (found_of_outcome "const o = { indexOfFrom: 1 };\nprint_line(`${o.indexOfFrom}`);\n") "found";
  same "the search calls, by their callee's place"
    (match Kava_program.owned ~file:"t.kava" "print_line(`${indexOfFrom(\"ab\", \"b\", 0)} ${indexOfFrom(\"a\", \"a\", 0)}`);\n" with
     | Ok owned -> String.concat " " (List.filter_map (fun (name, p) -> if name = "indexOfFrom" then Some (place p) else None) (Rules_on_bindings.own_calls owned.bindings))
     | Error refusal -> refusal.why)
    "1:15 1:44";
  let over owner key = Printf.sprintf "builtins: this writes over %s `%s`, and kava's builtins are fixed: name your own function instead" owner key in
  same "a known array's builtin method written over is refused" (found_of_outcome "const xs = [1];\nxs.push = 1;\nprint_line(`${xs}`);\n") ("builtins 2:1 " ^ over "an array's" "push");
  same "near miss: a property no builtin has" (found_of_outcome "const xs = [1];\nxs.pushed = 1;\nprint_line(`${xs}`);\n") "found";
  same "near miss: an array's `at`, costed but with no signature" (found_of_outcome "const xs = [1];\nxs.at = 1;\nprint_line(`${xs}`);\n") "found";
  same "a string's, through another variable" (found_of_outcome "const a = \"s\";\nconst b = a;\nb[\"slice\"] = 1;\nprint_line(`${b}`);\n") ("builtins 3:1 " ^ over "a string's" "slice");
  same "near miss: of a parameter, whose kind the rules don't read" (found_of_outcome "function f(xs) {\n  xs.push = 1;\n}\nf([1]);\n") "found";
  same "near miss: of two variables given each other, a cycle" (found_of_outcome "let a = [];\nlet b = a;\na = b;\nb.slice = 1;\nprint_line(`${a}`);\n") "found";
  same "near miss: of a variable given an array and a string" (found_of_outcome "let a = [];\na = \"s\";\na.slice = 1;\nprint_line(`${a}`);\n") "found";
  same "a global's prototype written is refused" (found_of_outcome "Array.prototype.slice = 1;\n")
    "builtins 1:1 builtins: this writes into `Array.prototype`, and kava's builtins are fixed: name your own function instead";
  same "near miss: a program's own `prototype`" (found_of_outcome "const Thing = { prototype: {} };\nThing.prototype.slice = 1;\nprint_line(`${Thing}`);\n") "found"

let ruled_outcome text =
  let refused (refusal : Refusal.t) = Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why in
  match Kava_program.ruled ~file:"t.kava" text with
  | Error refusal -> refused refusal
  | Ok ruled -> ( match Kava_program.arity_reported ruled with Error refusal -> refused refusal | Ok () -> "read")

let () =
  let judged text = match Kava_reader.read ~file:"t.kava" text with Ok reader -> string_of_bool (Judged.is_judged reader) | Error refusal -> refusal.why in
  same "a typed `const` is judged" (judged "const n: i32 = 1;\nprint_line(`${n}`);\n") "true";
  same "a typed parameter is judged" (judged "function f(n: i32): i32 {\n  return n;\n}\nprint_line(`${f(1)}`);\n") "true";
  same "a conversion named is judged" (judged "print_line(`${toI32(1)}`);\n") "true";
  same "near miss: no type and no conversion" (judged "const n = 1;\nprint_line(`${n}`);\n") "false";
  let handover = "function keep(own list) { return list.length; }\n" in
  same "a `const` handed over is refused" (ruled_outcome (handover ^ "const xs = [1, 2];\nkeep(own xs);\n"))
    "handovers 3:10 `own` hands over a variable it can then poison, and `xs` is a `const`: declare it `own let xs`, or pass it without `own`";
  same "near miss: a `let` handed over" (ruled_outcome (handover ^ "let xs = [1, 2];\nkeep(own xs);\n")) "read";
  same "near miss: a function's own `let` of a `const`'s name"
    (ruled_outcome (handover ^ "function g() {\n  own let xs = [1];\n  return keep(own xs);\n}\nconst xs = [1, 2];\nprint_line(`${g()} ${xs}`);\n")) "read";
  let outer body = "function outer(n) {\n  if (n > 0) {\n" ^ body ^ "    print_line(`${small()}`);\n  }\n  return n;\n}\nprint_line(`${outer(1)}`);\n" in
  same "a function declared inside a block is refused" (ruled_outcome (outer "    function small() {\n      return 99;\n    }\n"))
    "block-functions 3:5 `small` is a function declared inside a block: declare it at the top of a function or the program, or bind it with `const`";
  same "near miss: bound with `const` in the block" (ruled_outcome (outer "    const small = function () {\n      return 99;\n    };\n")) "read";
  same "near miss: declared at a function's top"
    (ruled_outcome "function outer(n) {\n  function small() {\n    return 99;\n  }\n  return small() + n;\n}\nprint_line(`${outer(1)}`);\n") "read";
  let functions = "function report() {\n  print_line(`${total()}`);\n}\nfunction total() {\n  return base + 1;\n}\n" in
  same "a top-level call before a `const` its callee's callee reads is refused" (ruled_outcome (functions ^ "report();\nconst base = 2;\n"))
    "early-calls 7:1 `report` reads `base`, which is declared at line 8; JavaScript throws if it's read before then: move the declaration above this call";
  same "near miss: the `const` above the call" (ruled_outcome (functions ^ "const base = 2;\nreport();\n")) "read";
  same "near miss: a parameter of the `const`'s name hides it"
    (ruled_outcome "function total(base) {\n  return base + 1;\n}\nprint_line(`${total(1)}`);\nconst base = 2;\n") "read";
  same "near miss: a call inside a function body is no top-level call"
    (ruled_outcome (functions ^ "function later() {\n  report();\n}\nconst base = 2;\nlater();\n")) "read";
  same "a cycle of calls reaches the `const` too"
    (ruled_outcome "function a() {\n  return b() + K;\n}\nfunction b() {\n  return a();\n}\nprint_line(`${b()}`);\nconst K = 1;\n")
    "early-calls 7:15 `b` reads `K`, which is declared at line 8; JavaScript throws if it's read before then: move the declaration above this call";
  same "the earliest later `const` is named"
    (ruled_outcome "function f() {\n  return J + K;\n}\nprint_line(`${f()}`);\nconst K = 1;\nconst J = 2;\n")
    "early-calls 4:15 `f` reads `K`, which is declared at line 5; JavaScript throws if it's read before then: move the declaration above this call";
  let switch_of cases = "const k = 1;\nswitch (k) {\n" ^ cases ^ "}\n" in
  same "a case reads another case's `let`"
    (ruled_outcome (switch_of "  case 0:\n    let x = 1;\n    break;\n  case 1:\n    print_line(`${x}`);\n"))
    "early-calls 7:19 `x` is read here, but it is declared in another case of this switch, `case 0:` (line 4): each case's declarations are its own (JavaScript throws when a case uses one its own case hasn't run): declare `x` above the switch";
  same "a case writes another case's `let`"
    (ruled_outcome (switch_of "  case 0:\n    let x = 1;\n    print_line(`${x}`);\n    break;\n  default:\n    x = 2;\n"))
    "early-calls 8:5 `x` is written here, but it is declared in another case of this switch, `case 0:` (line 4): each case's declarations are its own (JavaScript throws when a case uses one its own case hasn't run): declare `x` above the switch";
  same "a function written in another case reads it"
    (ruled_outcome (switch_of "  case 0:\n    const x = 1;\n    break;\n  case 1:\n    print_line(`${[1].map((v) => v + x)}`);\n"))
    "early-calls 7:38 `x` is read here, but it is declared in another case of this switch, `case 0:` (line 4): each case's declarations are its own (JavaScript throws when a case uses one its own case hasn't run): declare `x` above the switch";
  same "near miss: a `let` read in its own case" (ruled_outcome (switch_of "  case 0:\n    let x = 1;\n    print_line(`${x}`);\n    break;\n  case 1:\n    print_line(`${2}`);\n")) "read";
  same "near miss: each case's declaration in a block of its own"
    (ruled_outcome (switch_of "  case 0: {\n    let x = 1;\n    print_line(`${x}`);\n    break;\n  }\n  case 1: {\n    let x = 2;\n    print_line(`${x}`);\n  }\n"))
    "read";
  same "near miss: declared above the switch" (ruled_outcome ("let x = 0;\n" ^ switch_of "  case 0:\n    x = 1;\n    break;\n  case 1:\n    print_line(`${x}`);\n")) "read";
  let g = "function g() {\n  return X;\n}\n" in
  let pair name before after expected =
    same name (ruled_outcome (g ^ before ^ "const X = 1;\n" ^ after)) expected;
    same ("near miss: " ^ name ^ ", the declaration first") (ruled_outcome (g ^ "const X = 1;\n" ^ before ^ after)) "read"
  in
  let throws = "JavaScript throws if it's read before then: move the declaration above this call" in
  pair "an arrow bound by `const`, called" "const k = () => g();\nk();\n" "" ("early-calls 5:1 `k` reads `X`, which is declared at line 6; " ^ throws);
  pair "a function called where it is written" "(function () {\n  g();\n})();\n" "" ("early-calls 4:2 this function reads `X`, which is declared at line 7; " ^ throws);
  pair "a callback a builtin runs" "print_line(`${[1].map((v) => g())}`);\n" ""
    ("early-calls 4:22 this call may run `g`, which reads `X`, which is declared at line 5; " ^ throws);
  pair "a method of an object it is stored in" "const o = { g };\no.g();\n" ""
    ("early-calls 5:4 this call may run `g`, which reads `X`, which is declared at line 6; " ^ throws);
  same "a class's method, on an instance" (ruled_outcome "class C {\n  m() {\n    return X;\n  }\n}\nprint_line(`${new C().m()}`);\nconst X = 1;\n")
    ("early-calls 6:19 this call may run `m`, which reads `X`, which is declared at line 7; " ^ throws);
  same "near miss: a class's method, the declaration first" (ruled_outcome "class C {\n  m() {\n    return X;\n  }\n}\nconst X = 1;\nprint_line(`${new C().m()}`);\n") "read";
  same "a `let` counts as a `const` does" (ruled_outcome (g ^ "g();\nlet X = 1;\n")) ("early-calls 4:1 `g` reads `X`, which is declared at line 5; " ^ throws);
  same "near miss: the `let` first" (ruled_outcome (g ^ "let X = 1;\ng();\n")) "read";
  same "a top-level read before the declaration, in an untyped program" (ruled_outcome "print_line(`${X}`);\nconst X = 1;\n")
    "early-calls 1:15 `X` is read here, but it is declared at line 2; JavaScript throws if it's read before then: move the declaration above this read";
  same "near miss: `typeof` of a function reads it, and runs nothing" (ruled_outcome (g ^ "const t = typeof g;\nprint_line(`${t}`);\nconst X = 1;\n")) "read";
  same "near miss: a function used as a value only after the declaration" (ruled_outcome (g ^ "print_line(`${1}`);\nconst X = 1;\nprint_line(`${[1].map(g)}`);\n")) "read";
  same "an addition whose enforcement isn't built is refused" (ruled_outcome "for (const x of [1]) cost constant {\n  print_line(`${x}`);\n}\n")
    "enforced-only 1:22 a loop's `cost` isn't enforced yet, so a program can't use it";
  same "near miss: the loop with no `cost`" (ruled_outcome "for (const x of [1]) {\n  print_line(`${x}`);\n}\n") "read";
  same "a `Math` member given no argument is refused" (ruled_outcome "print_line(`${Math.floor()}`);\n")
    "arity 1:25 arity: `Math.floor` takes exactly 1 argument, and is given 0: pass exactly those";
  same "near miss: given one" (ruled_outcome "print_line(`${Math.floor(1)}`);\n") "read";
  same "an array literal's push given two is refused" (ruled_outcome "[1, 2].push(3, 4);\n")
    "arity 1:12 arity: `an array's push` takes exactly 1 argument, and is given 2: push one value a call, a loop for many";
  same "near miss: a parameter's push, of a kind the rules don't read" (ruled_outcome "function f(xs) {\n  xs.push(3, 4);\n}\nf([1]);\n") "read";
  same "near miss: a judged program's counts are typing's, not this rule's" (ruled_outcome "const n: i32 = 1;\nprint_line(`${Math.floor()} ${n}`);\n") "read"

let () =
  let chain links =
    let text = Buffer.create (links * 32) in
    Buffer.add_string text "let a0 = [];\n";
    for i = 1 to links do
      Buffer.add_string text (Printf.sprintf "let a%d = a%d;\n" i (i - 1))
    done;
    Buffer.add_string text (Printf.sprintf "a%d.push = 1;\n" links);
    Buffer.contents text
  in
  let walk_words text =
    let _, tree = ownership_input text in
    let before = Gc.minor_words () in
    let facts = Bindings_walk.facts tree in
    let _ : (unit, Refusal.t) result = Rules_on_bindings.builtins_kept facts (Receiver_kinds.table facts) in
    Gc.minor_words () -. before
  in
  let ratio = walk_words (chain 2000) /. walk_words (chain 500) in
  check (Printf.sprintf "the bindings walk and the receiver kinds grow linearly: words ratio %.2f at 500 against 2000 variables (bound %.1f)" ratio words_ratio_bound)
    (ratio <= words_ratio_bound)

let () =
  same "a named function expression's `lent` parameter is held in its own body"
    (found_of_outcome "const f = function g(lent q) {\n  return q.take(0);\n};\nown const a = [[1]];\nprint_line(`${f(lent a)}`);\n")
    "found 2:10 `q` is lent, and `take` would change it: lend it for change instead (`inout q`)";
  same "near miss: `inout`, placed" (found_of_outcome "const f = function g(inout q) {\n  return q.take(0);\n};\nown const a = [[1]];\nprint_line(`${f(inout a)}`);\n")
    "found";
  same "a named function expression's typed parameter, read once at its offset"
    (found_of_outcome "const f = function g(own xs: number[]): number {\n  return xs.length;\n};\nown const a = [1];\nprint_line(`${f(own a)}`);\n") "found";
  (match Parser.unresolved_program "const f = function g() { return 1; };\n" with
   | Error _ -> check "the F1 pin's program parses" false
   | Ok tree ->
     check "near miss: the tree as parsed holds no Desugared node at a C1 key"
       (match Tree_invariants.check_operation_keys tree with _ -> true | exception Tree_invariants.Broken _ -> false);
     let pinned_return (s : Ast.statement) : Ast.statement =
       match s with
       | Return (Name (_, _, position) as callee) ->
         Return (Call { callee; arguments = []; position; span = { start_offset = position.offset; end_offset = position.offset + 8 } })
       | other -> other
     in
     let pinned (s : Ast.statement) : Ast.statement =
       match s with
       | Declare (binding, [ ({ init = Some (Call ({ callee = Function wrapper; _ } as call)); _ } as declarator) ]) ->
         let wrapper = { wrapper with statements = List.map pinned_return wrapper.statements } in
         Declare (binding, [ { declarator with init = Some (Call { call with callee = Function wrapper }) } ])
       | other -> other
     in
     let tree = { tree with statements = List.map pinned tree.statements } in
     check "a Desugared call at the Written wrapper call's key breaks F1"
       (match Tree_invariants.check_operation_keys tree with _ -> false | exception Tree_invariants.Broken why -> String.starts_with ~prefix:"F1: a Desugared node at 1:11 is a call at a C1 key" why))

let spans_outcome ?(pin = fun (tree : Ast.program) -> tree) text =
  match (Parser.unresolved_program text, Lexer.tokens text) with
  | Ok tree, Ok tokens -> (match Tree_invariants.check_spans tokens (pin tree) with _ -> "holds" | exception Tree_invariants.Broken why -> why)
  | _ -> "no parse"

let binary_end_pinned end_offset (tree : Ast.program) : Ast.program =
  match tree.statements with
  | Expression (Binary b) :: rest -> { tree with statements = Expression (Binary { b with span = { b.span with end_offset } }) :: rest }
  | _ -> invalid_arg "binary_end_pinned: no Binary first"

let () =
  same "near miss: `a + 1`, as parsed, holds" (spans_outcome "a + 1;\n") "holds";
  same "`a + 1` with its span ending at `+` breaks F6" (spans_outcome ~pin:(binary_end_pinned 3) "a + 1;\n")
    "F6: a Binary at 1:3 spans bytes 0 to 3, but its operands and tokens span 0 to 5";
  same "`(1) + (2 && 3)` with its span ending at `+` breaks F6" (spans_outcome ~pin:(binary_end_pinned 5) "(1) + (2 && 3);\n")
    "F6: a Binary at 1:5 spans bytes 0 to 5, but its operands and tokens span 0 to 14";
  same "near miss: `(1) + (2 && 3)`, as parsed, holds" (spans_outcome "(1) + (2 && 3);\n") "holds";
  same "literal and positionless operands at both ends hold"
    (spans_outcome
       "let o = {};\nf(1, 'a',);\nf({ a: 1 });\nx[0] = -1;\ny = true ? null : `t`;\nz = (1 || 2) * f(x => ({}));\nnew C(1);\nw = [1][0];\nv = !(undefined ?? 0);\n")
    "holds";
  List.iter
    (fun text -> same ("a target's receiver no position places holds: " ^ text) (spans_outcome text) "holds")
    [ "({}).x = 1;\n"; "({})[k] = 1;\n"; "`a`.x = 1;\n"; "(true ? {} : {}).x = 1;\n"; "({}).x++;\n"; "++({}).x;\n"; "(({}).x) = 1;\n" ];
  same "400 nested parentheses around a literal hold" (spans_outcome ("x = 0 + " ^ String.make 400 '(' ^ "1" ^ String.make 400 ')' ^ ";\n")) "holds"

let () =
  let bindings_outcome ?(pin = fun (tree : Ast.program) -> tree) text =
    match Parser.parsed_program text with
    | Ok parsed ->
      (match Tree_invariants.check_bindings (Resolve.program { parsed with tree = pin parsed.tree } Ast.Core) with _ -> "holds" | exception Tree_invariants.Broken why -> why)
    | Error _ -> "no parse"
  in
  let text = "try {\n  f();\n} catch (e) {\n  g(e);\n}\n" in
  same "near miss: a catch clause binding `e`, resolved, holds" (bindings_outcome text) "holds";
  let unscoped (tree : Ast.program) : Ast.program =
    match tree.statements with
    | Try ({ handler = Some clause; _ } as tried) :: rest -> { tree with statements = Try { tried with handler = Some { clause with bound = Option.map (fun (bound, (declared : Ast.scope)) -> (bound, { declared with names = [] })) clause.bound } } :: rest }
    | _ -> invalid_arg "unscoped: no try first"
  in
  same "a catch clause whose scope lacks its binding's names breaks F7" (bindings_outcome ~pin:unscoped text) "F7: a catch clause at 3:3 has a scope that is not its binding's names";
  (match Parser.parsed_program "{\n  f();\n}\nswitch (x) {\n  case 1:\n    f();\n}\n" with
   | Ok parsed ->
     let resolved = Resolve.program parsed Ast.Core in
     check "a block and a switch that declare nothing have no scope, so no base, after Resolve"
       (match resolved.tree.statements with [ Block_statement { scope = None; _ }; Switch { scope = None; _ } ] -> true | _ -> false)
   | Error _ -> check "the unscoped block's program parses" false)

let () =
  same "an item of numbers written out is no array" (found_of_outcome "for (const n of [1, 2]) {\n  n.join = 0;\n}\n") "found";
  same "near miss: an item of arrays written out is an array"
    (found_of_outcome "for (const n of [[1], [2]]) {\n  n.join = 0;\n}\n")
    "builtins 2:3 builtins: this writes over an array's `join`, and kava's builtins are fixed: name your own function instead";
  same "an item of strings and arrays mixed is unknown" (found_of_outcome "for (const n of [\"a\", [2]]) {\n  n.slice = 0;\n}\n") "found";
  same "an item of a spread is unread" (found_of_outcome "const xs = [[1]];\nfor (const n of [...xs]) {\n  n.join = 0;\n}\n") "found";
  same "an inner array shadowing an outer string is an array"
    (found_of_outcome "const xs = \"s\";\nfunction f() {\n  const xs = [1];\n  xs.push = 1;\n}\nf();\n")
    "builtins 4:3 builtins: this writes over an array's `push`, and kava's builtins are fixed: name your own function instead";
  same "near miss: an inner string shadowing an outer array is a string, whose `push` is no builtin"
    (found_of_outcome "const xs = [1];\nfunction f() {\n  const xs = \"s\";\n  xs.push = 1;\n}\nf();\n") "found";
  List.iter
    (fun (said, text) -> same ("known gap, passes today: " ^ said) (found_of_outcome text) "found")
    [ ("a write through a parameter", "function f(xs) {\n  xs.push = 1;\n}\nf([1]);\n");
      ("a write of a builtin's name on a member's value", "const o = { a: [1] };\no.a.push = 1;\n");
      ("a global's prototype through an alias", "const A = Array;\nA.prototype.push = 1;\n");
      ("`__proto__` through a computed key", "const k = \"__proto__\";\nconst o = {};\nprint_line(`${o[k]}`);\n") ];
  let proto = "builtins: `__proto__` reaches an object's prototype, where the builtins live, and kava's builtins are fixed: name the property something else" in
  let global = "builtins: `globalThis` reaches every builtin by another name, past the rules that hold each one: call a builtin by its own name" in
  let assign = "builtins: `Object.assign` writes properties by a call, past the rules that hold each write: write each property, `o.key = value`" in
  List.iter
    (fun (said, text, expected) -> same said (found_of_outcome text) expected)
    [ ("a write through `__proto__`", "[].__proto__.push = 1;\n", "builtins 1:3 " ^ proto);
      ("`__proto__` read", "const o = {};\nprint_line(`${o.__proto__}`);\n", "builtins 2:16 " ^ proto);
      ("`__proto__` written", "const o = {};\no.__proto__ = {};\n", "builtins 2:1 " ^ proto);
      ("`[\"__proto__\"]` written", "const o = {};\no[\"__proto__\"] = 1;\n", "builtins 2:1 " ^ proto);
      ("`__proto__` destructured", "const { __proto__: p } = {};\nprint_line(`${p}`);\n", "builtins 1:20 " ^ proto);
      ("`__proto__` as a shorthand key", "const __proto__ = 1;\nprint_line(`${{ __proto__ }}`);\n", "builtins 2:17 " ^ proto);
      ("near miss: a property named `proto`", "const o = { proto: 1 };\no.proto = 2;\nprint_line(`${o.proto} ${o[\"proto\"]}`);\n", "found");
      ("`Object.assign` on a prototype", "Object.assign(Array.prototype, { push: 1 });\n", "builtins 1:7 " ^ assign);
      ("`Object.assign` as a value", "const f = Object.assign;\n", "builtins 1:17 " ^ assign);
      ("`Object[\"assign\"]` called", "Object[\"assign\"]({}, {});\n", "builtins 1:7 " ^ assign);
      ("near miss: an object with an `assign` method", "const o = { assign: (a) => a };\nprint_line(`${o.assign(1)} ${Object.keys(o)}`);\n", "found");
      ("a global's prototype reached through `globalThis`", "globalThis.Array.prototype.push = 1;\n", "builtins 1:1 " ^ global);
      ("`Math` reached through `globalThis`", "print_line(`${globalThis.Math.pow(2, 3)}`);\n", "builtins 1:15 " ^ global);
      ("`globalThis` declared as a local", "function f() {\n  const globalThis = 1;\n  return globalThis;\n}\nf();\n", "builtins 2:9 " ^ global);
      ("`globalThis` as a parameter", "function f(globalThis) {\n  return 1;\n}\nf(1);\n", "builtins 1:12 " ^ global);
      ("near miss: a local named `globalThat`", "const globalThat = 1;\nprint_line(`${globalThat}`);\n", "found");
      ("near miss: a property named `globalThis`", "const o = { globalThis: 1 };\nprint_line(`${o.globalThis}`);\n", "found");
      ("near miss: an object's method named `globalThis`", "const o = { globalThis() { return 1; } };\nprint_line(`${o.globalThis()}`);\n", "found");
      ("near miss: a class's method named `globalThis`", "class C {\n  globalThis() {\n    return 1;\n  }\n}\nprint_line(`${new C().globalThis()}`);\n", "found");
      ("a function declared as `globalThis`", "function globalThis() {\n  return 1;\n}\n", "builtins 1:1 " ^ global);
      ("a function expression named `globalThis`", "const f = function globalThis() {\n  return 1;\n};\n", "builtins 1:11 " ^ global);
      ("`__proto__` read by a template key", "const o = {};\nprint_line(`${o[`__proto__`]}`);\n", "builtins 2:16 " ^ proto);
      ("`__proto__` written by a template key", "const o = {};\no[`__proto__`] = 1;\n", "builtins 2:1 " ^ proto);
      ("`Object.assign` by a template key", "Object[`assign`]({}, {});\n", "builtins 1:7 " ^ assign);
      ("`assign` destructured from `Object`", "const { assign } = Object;\n", "builtins 1:9 " ^ assign);
      ("`assign` destructured from `Object` and renamed", "const { assign: a } = Object;\n", "builtins 1:17 " ^ assign);
      ("near miss: `keys` destructured from `Object`", "const { keys } = Object;\nprint_line(`${keys({ a: 1 })}`);\n", "found");
      ("near miss: `assign` destructured from an object of the program's", "const { assign } = { assign: 1 };\nprint_line(`${assign}`);\n", "found") ];
  let not_member name = Printf.sprintf "builtins: `Object.%s` isn't one of kava's `Object` members, which are `keys`, `values` and `entries`: anything else reaches past the rules that hold the builtins" name in
  let reflect = "builtins: `Reflect` reaches every object's properties by a call, past the rules that hold each one: read and write each property by name" in
  let maker = "builtins: `Function` makes functions from text, past every rule: write the function out" in
  let console_said = "output: `console` is JavaScript's output, not kava's: print a line with `print_line(s)`, its text a template, `print_line(`n ${n}`)`" in
  same "`Object`'s allow-list is the table's" (String.concat " " Builtin_table.object_members) "keys values entries";
  check "an `Object` member takes the object it reads" (Builtin_table.signature (Of_object "keys") = Some [ Passed ] && Builtin_table.signature (Of_object "assign") = None);
  List.iter
    (fun (said, text, expected) -> same said (found_of_outcome text) expected)
    [ ("`Object.defineProperty` called", "Object.defineProperty({}, \"a\", { value: 1 });\n", "builtins 1:7 " ^ not_member "defineProperty");
      ("`Object.setPrototypeOf` called", "Object.setPrototypeOf({}, null);\n", "builtins 1:7 " ^ not_member "setPrototypeOf");
      ("`Object.create` as a value", "const make = Object.create;\n", "builtins 1:20 " ^ not_member "create");
      ("`Object.prototype` read", "print_line(`${Object.prototype}`);\n", "builtins 1:21 " ^ not_member "prototype");
      ("`getPrototypeOf` destructured from `Object`", "const { getPrototypeOf } = Object;\n", "builtins 1:9 " ^ not_member "getPrototypeOf");
      ("near miss: `Object.keys`, `values` and `entries`", "const o = { a: 1 };\nprint_line(`${Object.keys(o)} ${Object.values(o)} ${Object.entries(o)}`);\n", "found");
      ("`Reflect` called", "Reflect.set({}, \"a\", 1);\n", "builtins 1:1 " ^ reflect);
      ("`Reflect` declared as a local", "const Reflect = 1;\n", "builtins 1:7 " ^ reflect);
      ("near miss: a local named `Reflection`", "const Reflection = 1;\nprint_line(`${Reflection}`);\n", "found");
      ("`console.log` called", "console.log(\"a\");\n", "builtins 1:1 " ^ console_said);
      ("`console` read as a value", "const c = console;\n", "builtins 1:11 " ^ console_said);
      ("`console.log` written", "console.log = 1;\n", "builtins 1:1 " ^ console_said);
      ("`Function` called", "const f = Function(\"return 1\");\n", "builtins 1:11 " ^ maker);
      ("`Function` as a parameter", "function g(Function) {\n  return 1;\n}\ng(1);\n", "builtins 1:12 " ^ maker);
      ("near miss: a property named `Function`", "const o = { Function: 1 };\nprint_line(`${o.Function}`);\n", "found") ];
  let over said = Printf.sprintf "builtins: this writes %s, and kava's builtins are fixed: name your own function instead" said in
  List.iter
    (fun (said, text, expected) -> same said (found_of_outcome text) expected)
    [ ("`Object.keys` written", "Object.keys = 1;\n", "builtins 1:1 " ^ over "over `Object.keys`");
      ("`Array.isArray` written", "Array.isArray = 1;\n", "builtins 1:1 " ^ over "over `Array.isArray`");
      ("`String.fromCharCode` written by a compound assignment", "String.fromCharCode += 1;\n", "builtins 1:1 " ^ over "over `String.fromCharCode`");
      ("`Number.x` stepped", "Number.x++;\n", "builtins 1:1 " ^ over "over `Number.x`");
      ("`Object.keys` written by a string key", "Object[\"keys\"] = 1;\n", "builtins 1:1 " ^ over "over `Object.keys`");
      ("`Object.keys` written by a template key", "Object[`keys`] = 1;\n", "builtins 1:1 " ^ over "over `Object.keys`");
      ("a member of `Object` written by a computed key", "const k = \"keys\";\nObject[k] = 1;\n", "builtins 2:1 " ^ over "into `Object`");
      ("`Object.keys` as a destructuring target", "[Object.keys] = [1];\n", "builtins 1:1 " ^ over "over `Object.keys`");
      ("`Math.floor` written, refused as a use of `Math` first", "Math.floor = 1;\n", "math 1:1 math: `Math` is read only as a member, `Math.<name>`, which are `floor`, `ceil`, `round`, `trunc`, `abs`, `sign`, `sqrt`, `min`, `max`, `random`, `fround`, `imul`, `PI`, `E`: `**` is the integer power, and a power of numbers is `math_pow` from kava/lib/math.kava");
      ("near miss: a local `Math` object's member written", "function f() {\n  const Math = { floor: 1 };\n  Math.floor = 2;\n  return Math.floor;\n}\nprint_line(`${f()}`);\n", "found");
      ("near miss: a local `console` object's member written", "const console = { log: 1 };\nconsole.log = 2;\n", "found");
      ("near miss: an ordinary object's property written", "const o = { floor: 1 };\no.floor = 2;\no[\"keys\"] = 3;\nprint_line(`${o}`);\n", "found") ];
  let write_text = "builtins: this writes over an array's `push`, and kava's builtins are fixed: name your own function instead" in
  same "a builtin's write before a `globalThis` is the one reported"
    (found_of_outcome "const xs = [1];\nxs.push = 1;\nprint_line(`${globalThis}`);\n") ("builtins 2:1 " ^ write_text);
  same "a `globalThis` before a builtin's write is the one reported"
    (found_of_outcome "print_line(`${globalThis}`);\nconst xs = [1];\nxs.push = 1;\n") ("builtins 1:15 " ^ global)

let () =
  same "near miss: a claim on a declared function, not an arrow" (found_of_outcome "function f(n: i64): i64 cost linear(n) {\n  return n;\n}\nsize f(n) {\n  return [n];\n}\nprint_line(`${f(1)}`);\n") "found";
  same "near miss: ordinary code declaring another name" (found_of_outcome "ghost let seen = 0;\nfunction f() {\n  let unseen = 1;\n  return unseen;\n}\nprint_line(`${f()}`);\n") "found";
  same "near miss: a difference's smaller side a number"
    (found_of_outcome "function total(n: i64, k: i64): i64 cost linear(n - k) {\n  return n;\n}\nsize total(n) {\n  return [n, 0];\n}\nprint_line(`${total(2, 1)}`);\n") "found";
  let given ?(spread = false) count : Coercions.call_given = { argument_count = count; has_spread = spread; receiver = Unspelled } in
  same "near miss: `Math.max` given two plain arguments" (fault_text (Coercions.arity_fault (Of_math "max") (given 2))) "<held>";
  same "near miss: an array's `pop` given none" (fault_text (Coercions.arity_fault (Of_array "pop") (given 0))) "<held>";
  let parameters_count outcome = match outcome with Ok rules -> string_of_int (List.length rules) | Error why -> why in
  same "near miss: a global the table lists, beside the timers" (parameters_count (Coercions.parameters (Of_global "parseFloat") 1)) "1";
  same "near miss: a string's method the table lists, beside `localeCompare`" (parameters_count (Coercions.parameters (Of_text "toLowerCase") 0)) "0";
  check "`Math.PI` is a constant with no signature" (Builtin_table.is_constant (Of_math "PI") && Builtin_table.signature (Of_math "PI") = None);
  check "near miss: `Math.sqrt` is called with one number" (not (Builtin_table.is_constant (Of_math "sqrt")) && Builtin_table.signature (Of_math "sqrt") = Some [ Number ]);
  same "a constant called is refused" (fault_text (Coercions.arity_fault (Of_math "E") (given 0))) "arity: `Math.E` is a number, not a function: read it as `Math.E`, with no call";
  check "both are still `Math`'s allow-listed members" (List.mem "PI" Builtin_table.math_members && List.mem "E" Builtin_table.math_members)

let () =
  let claimed n =
    let names = List.init n (fun i -> Printf.sprintf "p%d" i) in
    Printf.sprintf "function f(%s): i64 cost linear(%s) {\n  return 0;\n}\nsize f(%s) {\n  return [%s];\n}\nprint_line(`${1}`);\n"
      (String.concat ", " (List.map (fun name -> name ^ ": i64") names)) (String.concat " + " names) (String.concat ", " names) (String.concat ", " names)
  in
  check "a claim over 30 parameters is measured" (found_of_outcome (claimed 30) = "found");
  ()

let class_table_outcome ?(pin = fun (table : Class_desugaring.class_table) -> table) text =
  match Parser.parsed_program text with
  | Error (fault : Lexer.fault) -> "fault: " ^ fault.why
  | Ok parsed -> (
    let classes = pin parsed.classes in
    match Tree_invariants.check_classes parsed.tree classes with
    | exception Tree_invariants.Broken why -> why
    | _ ->
      let method_text (own : Class_desugaring.class_method) = Printf.sprintf "%s%s %d" (if own.is_static then "static " else "") own.method_name own.method_number in
      let entry_text (key, (entry : Class_desugaring.class_entry)) =
        Printf.sprintf "%d %s<%s constructor %d maker %d [%s] %d declarators" key entry.class_name
          (match entry.parent_name with Some parent -> parent | None -> "-")
          entry.constructor_number entry.maker_number
          (String.concat ", " (List.map method_text entry.own_methods))
          (List.length entry.declarator_positions)
      in
      String.concat "; " (List.map entry_text (Class_desugaring.Offset_map.bindings classes)))

let () =
  let base = "class A {\n  constructor(x) {\n    this.x = x;\n  }\n  get() {\n    return this.x;\n  }\n}\n" in
  same "inheritance: the child's entry names its parent"
    (class_table_outcome (base ^ "class B extends A {\n  constructor(x) {\n    super(x);\n  }\n  more() {\n    return super.get();\n  }\n}\n"))
    "0 A<- constructor 0 maker 2 [get 1] 3 declarators; 84 B<A constructor 3 maker 5 [more 4] 4 declarators";
  same "near miss: a second class that extends nothing has no parent"
    (class_table_outcome (base ^ "class B {\n  more() {\n    return 1;\n  }\n}\n"))
    "0 A<- constructor 0 maker 2 [get 1] 3 declarators; 84 B<- constructor 4 maker 5 [more 3] 3 declarators";
  same "static methods are marked static, after the instance methods"
    (class_table_outcome "class A {\n  static make() {\n    return new A();\n  }\n  plain() {\n    return 1;\n  }\n}\n")
    "0 A<- constructor 2 maker 3 [plain 1, static make 0] 4 declarators";
  same "near miss: without `static`, both are instance methods"
    (class_table_outcome "class A {\n  make() {\n    return new A();\n  }\n  plain() {\n    return 1;\n  }\n}\n")
    "0 A<- constructor 2 maker 3 [make 0, plain 1] 3 declarators";
  same "a class with no constructor: the default constructor's number"
    (class_table_outcome "class A {\n  f() {\n    return 1;\n  }\n}\n")
    "0 A<- constructor 1 maker 2 [f 0] 3 declarators";
  same "near miss: a written constructor's number"
    (class_table_outcome "class A {\n  constructor() {}\n  f() {\n    return 1;\n  }\n}\n")
    "0 A<- constructor 0 maker 2 [f 1] 3 declarators";
  same "a derived class with no constructor"
    (class_table_outcome "class A {}\nclass B extends A {}\n")
    "0 A<- constructor 0 maker 1 [] 3 declarators; 11 B<A constructor 2 maker 3 [] 4 declarators";
  same "nested classes: in a function and in a method, each keyed at its keyword"
    (class_table_outcome "function f() {\n  class A {}\n  return new A();\n}\nclass B {\n  m() {\n    class C {}\n    return new C();\n  }\n}\n")
    "17 A<- constructor 0 maker 1 [] 3 declarators; 48 B<- constructor 6 maker 7 [m 5] 3 declarators; 70 C<- constructor 3 maker 4 [] 3 declarators";
  same "near miss: the same classes at the top level"
    (class_table_outcome "class A {}\nclass B {\n  m() {\n    return 1;\n  }\n}\nclass C {}\n")
    "0 A<- constructor 0 maker 1 [] 3 declarators; 11 B<- constructor 3 maker 4 [m 2] 3 declarators; 49 C<- constructor 5 maker 6 [] 3 declarators";
  same "a class expression is refused, so no table"
    (class_table_outcome "const A = class {};\n")
    "fault: unsupported: class expressions";
  same "near miss: a class declaration has its entry"
    (class_table_outcome "class A {}\n")
    "0 A<- constructor 0 maker 1 [] 3 declarators";
  same "`extends` of a class declared in a function that has ended is refused"
    (class_table_outcome "function f() {\n  class A {}\n}\nclass B extends A {}\n")
    "fault: unsupported: `extends A`, a class declared in a block, a switch or a function that has ended (declare it in this scope or one around it)";
  same "`extends` of a class declared in a block that has ended is refused"
    (class_table_outcome "{\n  class A {}\n}\nclass B extends A {}\n")
    "fault: unsupported: `extends A`, a class declared in a block, a switch or a function that has ended (declare it in this scope or one around it)";
  same "`extends` of a class declared in a switch's case is refused after the switch"
    (class_table_outcome "switch (1) {\n  case 1:\n    class A {}\n}\nclass B extends A {}\n")
    "fault: unsupported: `extends A`, a class declared in a block, a switch or a function that has ended (declare it in this scope or one around it)";
  same "near miss: `extends` of a class declared earlier in the same scope"
    (class_table_outcome "function f() {\n  class A {}\n  class B extends A {}\n}\n")
    "17 A<- constructor 0 maker 1 [] 3 declarators; 30 B<A constructor 2 maker 3 [] 4 declarators";
  same "near miss: `extends` of a class declared earlier in an enclosing scope"
    (class_table_outcome "class A {}\nfunction f() {\n  class B extends A {}\n}\n")
    "0 A<- constructor 0 maker 1 [] 3 declarators; 28 B<A constructor 2 maker 3 [] 4 declarators";
  same "near miss: `extends` of a class declared later keeps its own refusal"
    (class_table_outcome "class B extends A {}\nclass A {}\n")
    "fault: unsupported: `extends` of anything but a class declared above";
  same "no class: an empty table, which holds" (class_table_outcome "const a = 1;\n") "";
  let renamed table = Class_desugaring.Offset_map.map (fun (entry : Class_desugaring.class_entry) -> { entry with class_name = "Z" }) table in
  same "a pinned entry with the wrong name breaks F8" (class_table_outcome ~pin:renamed "class A {}\n") "F8: the class at 1:1 (byte 0)'s entry is named `Z`, not its maker's name";
  let dropped table = Class_desugaring.Offset_map.remove 0 table in
  same "a class with no entry breaks F8" (class_table_outcome ~pin:dropped "class A {}\n") "F8: the class at 1:1 (byte 0) has no class table entry";
  let extra table = Class_desugaring.Offset_map.add 99 (Class_desugaring.Offset_map.find 0 table) table in
  same "an entry with no class breaks F8" (class_table_outcome ~pin:extra "class A {}\n") "F8: the entry for `A` at byte 99 is no class in the tree";
  let static_flipped table =
    Class_desugaring.Offset_map.map
      (fun (entry : Class_desugaring.class_entry) -> { entry with own_methods = List.map (fun (own : Class_desugaring.class_method) -> { own with is_static = not own.is_static }) entry.own_methods })
      table
  in
  same "a method marked static that is not breaks F8" (class_table_outcome ~pin:static_flipped "class A {\n  f() {\n    return 1;\n  }\n}\n") "F8: the class at 1:1 (byte 0)'s static `f` (function 0) is none of the class's own statics in the tree";
  let four = "class A {\n  a() {\n    return 1;\n  }\n  b() {\n    return 2;\n  }\n  static s() {\n    return 3;\n  }\n  static t() {\n    return 4;\n  }\n}\n" in
  let methods_pinned change table =
    Class_desugaring.Offset_map.map (fun (entry : Class_desugaring.class_entry) -> { entry with own_methods = change entry.own_methods }) table
  in
  same "near miss: two methods and two statics, as parsed, hold" (class_table_outcome four) "0 A<- constructor 4 maker 5 [a 0, b 1, static s 2, static t 3] 5 declarators";
  let without_b = List.filter (fun (own : Class_desugaring.class_method) -> own.method_name <> "b") in
  same "a dropped method breaks F8" (class_table_outcome ~pin:(methods_pinned without_b) four) "F8: the class at 1:1 (byte 0)'s own method `b` (function 1) has no entry";
  same "an emptied method list breaks F8" (class_table_outcome ~pin:(methods_pinned (fun _ -> [])) four) "F8: the class at 1:1 (byte 0)'s own method `a` (function 0) has no entry";
  same "a duplicated method breaks F8" (class_table_outcome ~pin:(methods_pinned (fun owns -> Long_lists.append owns [ List.hd owns ])) four) "F8: the class at 1:1 (byte 0)'s method `a` (function 0) has two entries";
  let numbers_swapped (owns : Class_desugaring.class_method list) =
    let number_of name = (List.find (fun (own : Class_desugaring.class_method) -> own.method_name = name) owns).method_number in
    List.map
      (fun (own : Class_desugaring.class_method) ->
        match own.method_name with "s" -> { own with method_number = number_of "t" } | "t" -> { own with method_number = number_of "s" } | _ -> own)
      owns
  in
  same "statics with their numbers swapped break F8" (class_table_outcome ~pin:(methods_pinned numbers_swapped) four) "F8: the class at 1:1 (byte 0)'s static `s` (function 3) is none of the class's own statics in the tree";
  let static_renamed = List.map (fun (own : Class_desugaring.class_method) -> if own.method_name = "s" then { own with method_name = "u" } else own) in
  same "a renamed static breaks F8" (class_table_outcome ~pin:(methods_pinned static_renamed) four) "F8: the class at 1:1 (byte 0)'s static `u` (function 2) is none of the class's own statics in the tree";
  let orphaned table = Class_desugaring.Offset_map.map (fun (entry : Class_desugaring.class_entry) -> { entry with parent_name = None }) table in
  same "a child pinned with no parent breaks F8" (class_table_outcome ~pin:orphaned "class A {}\nclass B extends A {}\n") "F8: the class at 2:1 (byte 11)'s entry names a parent its instances' lineage does not";
  same "a derived class's constructor's parameter's default names its class"
    (found_of_outcome "class A {}\nclass B extends A {\n  constructor(a = 1) {\n    super();\n    this.a = a;\n  }\n}\nprint_line(`${new B(2).a}`);\n")
    "defaults 3:15 defaults: class `B`'s constructor's parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call";
  same "near miss: a method's parameter's default names the method"
    (found_of_outcome "class A {}\nclass B extends A {\n  m(a = 1) {\n    return a;\n  }\n}\nprint_line(`${new B().m(2)}`);\n")
    "defaults 3:5 defaults: `m`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call"

let class_chain length =
  "class C0 {\n  m0() {\n    return 0;\n  }\n}\n"
  ^ String.concat "" (List.init (length - 1) (fun i -> Printf.sprintf "class C%d extends C%d {\n  m%d() {\n    return super.m0();\n  }\n}\n" (i + 1) i (i + 1)))

let parse_words text =
  let before = Gc.minor_words () in
  (match Parser.parsed_program text with Ok _ -> () | Error (fault : Lexer.fault) -> failwith ("the parser refused a growth program: " ^ fault.why));
  Gc.minor_words () -. before

let () =
  same "near miss: a three-class chain parses, its last class the second's child"
    (match Parser.parsed_program (class_chain 3) with
     | Ok parsed -> (
       match List.rev (Class_desugaring.Offset_map.bindings parsed.classes) with
       | (_, last) :: _ -> last.class_name ^ "<" ^ Option.value last.parent_name ~default:"-"
       | [] -> "no class")
     | Error (fault : Lexer.fault) -> fault.why)
    "C2<C1";
  let ratio = parse_words (class_chain 2000) /. parse_words (class_chain 500) in
  check (Printf.sprintf "a class chain parses linearly: words ratio %.2f at 500 against 2000 classes (bound %.1f)" ratio words_ratio_bound) (ratio <= words_ratio_bound)

let () =
  let word line = Option.value ~default:"(none)" (Strip_refusals.why_word line) in
  same "a strip refusal's why opens with its word" (word "kava: type: x (line 1, column 1)\n") "type";
  same "near miss: a capitalized word is none" (word "kava: Type: x (line 1, column 1)\n") "(none)";
  same "near miss: two words before the colon are none" (word "kava: a cost: x (line 1, column 1)\n") "(none)";
  same "near miss: an empty word is none" (word "kava: : x (line 1, column 1)\n") "(none)";
  same "near miss: a line without `kava: ` is none" (word "cost: x (line 1, column 1)\n") "(none)";
  let proved text =
    match Strip_refusals.proved_outcome text with
    | Some Proved_reads -> "reads"
    | Some (Proved_refuses { step; line }) -> step ^ " " ^ line
    | None -> "none"
  in
  same "a `.proved` refusal reads as its step and its strip line" (proved "kava-proved 1\nrefused\ttyping\t2\t7\ttype: x\n")
    "typing kava: type: x (line 2, column 7)\n";
  same "a `.proved` read reads" (proved "kava-proved 1\njudged\tfalse\n") "reads";
  same "near miss: a refusal line short a field is none" (proved "kava-proved 1\nrefused\ttyping\t2\ttype: x\n") "none";
  same "near miss: no header is none" (proved "refused\ttyping\t2\t7\ttype: x\n") "none";
  let said (verdict : Strip_refusals.verdict) =
    match verdict with
    | Matched Typing -> "matched at typing"
    | Matched Arity -> "matched at arity"
    | Matched Earlier_steps -> "matched at the earlier steps"
    | Differs -> "differs"
    | Later_cost -> "later, cost"
    | Later_contracts -> "later, contracts"
    | Oracles_apart -> "oracles apart"
  in
  let at step line : Strip_refusals.proved = Proved_refuses { step; line } in
  let verdict strip proved middle = said (Strip_refusals.verdict ~strip ~proved ~middle) in
  let typed = "kava: type: `x` is declared i32 but given a string (line 2, column 7)\n" in
  same "a typing refusal the middle makes too matches" (verdict typed (at "typing" typed) (Some typed)) "matched at typing";
  same "near miss: the middle's line a column off differs"
    (verdict typed (at "typing" typed) (Some "kava: type: `x` is declared i32 but given a string (line 2, column 8)\n")) "differs";
  same "near miss: the middle reading the program differs" (verdict typed (at "typing" typed) None) "differs";
  let arity = "kava: arity: `f` takes 2 arguments, given 1 (line 3, column 1)\n" in
  same "an arity refusal the middle makes too matches" (verdict arity (at "arity" arity) (Some arity)) "matched at arity";
  same "near miss: an arity: refusal made at typing is counted at typing" (verdict arity (at "typing" arity) (Some arity)) "matched at typing";
  let found = "kava: `xs` is handed to `f` and then read (line 6, column 3)\n" in
  same "an earlier step's refusal the middle makes too matches" (verdict found (at "found" found) (Some found)) "matched at the earlier steps";
  same "near miss: an earlier step's refusal where the middle refuses at typing differs" (verdict found (at "found" found) (Some typed)) "differs";
  let claim = "kava: cost: `xs` is claimed but never measured (line 1, column 1)\n" in
  same "a cost: refusal at the claims step is compared" (verdict claim (at "claims" claim) (Some claim)) "matched at the earlier steps";
  same "near miss: a cost: refusal `.proved` reads past is the cost step's" (verdict claim Proved_reads None) "later, cost";
  same "near miss: a cost: refusal `.proved` refuses later, at typing, is the cost step's" (verdict claim (at "typing" typed) (Some typed)) "later, cost";
  let contract = "kava: the contract on `f` does not hold (line 5, column 1)\n" in
  same "near miss: `.proved` reads past a cost: refusal, and the middle refuses: differs" (verdict claim Proved_reads (Some typed)) "differs";
  same "near miss: `.proved` refuses at typing past a cost: refusal, and the middle reads: differs" (verdict claim (at "typing" typed) None) "differs";
  same "a cost: refusal `.proved` refuses past at the contracts, the middle reading, is the cost step's" (verdict claim (at "contracts" contract) None) "later, cost";
  same "near miss: the same, the middle refusing: differs" (verdict claim (at "contracts" contract) (Some typed)) "differs";
  same "near miss: a cost: refusal `.proved` refuses before cost with another line: the oracles part" (verdict claim (at "found" found) (Some found)) "oracles apart";
  same "a refusal `.proved` makes at the contracts is a later layer's" (verdict contract (at "contracts" contract) None) "later, contracts";
  same "near miss: the middle refusing what `.proved` refuses at the contracts differs" (verdict contract (at "contracts" contract) (Some typed)) "differs";
  same "near miss: `.proved` at the contracts with another line: the oracles part" (verdict contract (at "contracts" typed) None) "oracles apart";
  same "near miss: an unworded refusal `.proved` reads past: the oracles part" (verdict contract Proved_reads None) "oracles apart";
  same "near miss: a typing refusal `.proved` reads past: the oracles part" (verdict typed Proved_reads (Some typed)) "oracles apart"

let () =
  let text = "const a = 1;\n  expect a === 1;\nprint_line(`${a}`);\n" in
  match Kava_reader.read ~file:"pin.kava" text with
  | Error (refusal : Refusal.t) -> same "the expect pin reads" refusal.why ""
  | Ok facts ->
    let erased_with edits = applied text (Expect_edits.erased facts edits) in
    same "an insertion at the expect's own start, inside its deletion's spaces, goes with it"
      (erased_with [ Edits.insertion 15 "X" ]) "const a = 1;\n\nprint_line(`${a}`);\n";
    same "near miss: an insertion at the deletion's start belongs to the code beside it"
      (erased_with [ Edits.insertion 13 "X" ]) "const a = 1;\nX\nprint_line(`${a}`);\n"

let () =
  let stripped text =
    match Kava_program.typed ~file:"pin.kava" text with
    | Ok typed -> Kava_output.strip typed
    | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why
  in
  let typed_half = "function h(n: i32): i32 { return divTrunc(n, 2); }\nprint_line(`${h(7)}`);\n" in
  same "a proved divTrunc is Math.trunc, the comma's spaces kept" (stripped typed_half)
    "function h(n) { return Math.trunc((n) / ( 2)); }\nconsole.log(`${h(7)}`);\n";
  same "a proved divFloor is Math.floor, its first comma at depth 0"
    (stripped "function f(a: i32, b: i32): i32 { return a + b; }\nfunction h(n: i32): i32 { return divFloor(f(n, n), 2); }\nprint_line(`${h(-7)}`);\n")
    "function f(a, b) { return a + b; }\nfunction h(n) { return Math.floor((f(n, n)) / ( 2)); }\nconsole.log(`${h(-7)}`);\n";
  same "a proved wrapI32 is ToInt32" (stripped "function h(n: i32): i32 { return wrapI32(n * n); }\nprint_line(`${h(70000)}`);\n")
    "function h(n) { return ((n * n) | 0); }\nconsole.log(`${h(70000)}`);\n";
  same "a trailing comma goes from a division, a wrap and a conversion"
    (stripped "function h(n: i32, m: i64): i32 { return divTrunc(n, 2,) + wrapI32(n,) + toI32(m,); }\nprint_line(`${h(7, 8)}`);\n")
    "function h(n, m) { return Math.trunc((n) / ( 2)) + ((n) | 0) + (m); }\nconsole.log(`${h(7, 8)}`);\n";
  same "near miss: a search's trailing comma stays, in JavaScript's own call"
    (stripped "print_line(`${indexOfFrom(\"a,b\", \",\", 0,)}`);\n")
    "console.log(`${(\"a,b\").indexOf( \",\", 0,)}`);\n";
  same "a narrowing toI32 and a kept toNumber lose their names"
    (stripped "function h(n: i64): number { return toNumber(toI32(n)); }\nprint_line(`${h(7)}`);\n")
    "function h(n) { return ((n)); }\nconsole.log(`${h(7)}`);\n";
  same "near miss: an untyped value's divTrunc is refused, never left a call"
    (stripped "function h(n) { return divTrunc(n, 2); }\nprint_line(`${h(7)}`);\n")
    "refused: type: `divTrunc(n, 2)` divides two i32s or two i64s, and a value with no known type isn't one: write `Math.floor(a / b)` on numbers";
  same "near miss: an object's property named divTrunc is no call of kava's"
    (stripped "const o = { divTrunc: (a, b) => a - b };\nprint_line(`${o.divTrunc(7, 2)}`);\n")
    "const o = { divTrunc: (a, b) => a - b };\nconsole.log(`${o.divTrunc(7, 2)}`);\n";
  same "near miss: a local function named divTrunc can't shadow kava's: it is refused"
    (stripped "function u() { const divTrunc = (a, b) => a - b; return divTrunc(7, 2); }\nprint_line(`${u()}`);\n")
    "refused: type: `divTrunc` is kava's own builtin: a program may not declare it: rename it";
  same "a search is JavaScript's indexOf, from its first comma at depth 0"
    (stripped "print_line(`${indexOfFrom([\"a,b\"].join(\",\"), \",\", 0)}`);\n")
    "console.log(`${([\"a,b\"].join(\",\")).indexOf( \",\", 0)}`);\n";
  same "print_line is node's console.log in strip mode" (stripped "const n: i32 = 4;\nprint_line(`n ${n}`);\n") "const n = 4;\nconsole.log(`n ${n}`);\n";
  same "print_line of a number is refused" (stripped "const n: i32 = 4;\nprint_line(n);\n")
    "refused: type: `n` is a built-in's text, a string, but it is i32: pass a string";
  same "print_line used as a value is refused" (stripped "const f = print_line;\nf(\"a\");\n")
    "refused: output: `print_line` is kava's own output, written only as a call, `print_line(s)`: call it where the line is printed";
  same "near miss: an object's property named indexOfFrom is left alone"
    (stripped "const o = { indexOfFrom: (a, b) => a };\nprint_line(`${o.indexOfFrom(1, 2)}`);\n")
    "const o = { indexOfFrom: (a, b) => a };\nconsole.log(`${o.indexOfFrom(1, 2)}`);\n";
  same "a take is kava's method, and the method follows the program on a line of its own"
    (stripped "own const xs = [[1], [2]];\nconst a = xs.take(1);\nprint_line(`${a.length}`);")
    ("const xs = [[1], [2]];\nconst a = xs[$kava_take()](1);\nconsole.log(`${a.length}`);\n" ^ Check_texts.take_method);
  same "the take method's text" Check_texts.take_method "function $kava_take() {\n  if ($kava_take.key === undefined) {\n    const key = Symbol(\"kava take\");\n    const put = (proto, value) => Object.defineProperty(proto, key, { value });\n    put(Map.prototype, function (k) {\n      const v = this.get(k);\n      this.delete(k);\n      return v;\n    });\n    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });\n    put(Object.prototype, function () {\n      throw new Error(\"kava: `take` moves an item out of a Map or an Array\");\n    });\n    $kava_take.key = key;\n  }\n  return $kava_take.key;\n}\n";
  same "an optional take keeps its `?.`"
    (stripped "own const m = new Map([[\"k\", [4]]]);\nconst b = m?.take(\"k\");\nprint_line(`${b}`);\n")
    ("const m = new Map([[\"k\", [4]]]);\nconst b = m?.[$kava_take()](\"k\");\nconsole.log(`${b}`);\n" ^ Check_texts.take_method);
  same "near miss: a program with no take gets no method" (stripped "const xs = [[1], [2]];\nprint_line(`${xs.length}`);\n")
    "const xs = [[1], [2]];\nconsole.log(`${xs.length}`);\n";
  same "a typed edit inside an expect goes with the expect; one beside it stays"
    (stripped "function h(n: i32): i32 { return divTrunc(n, 2); }\nconst nine: i32 = 9;\nexpect divTrunc(nine, 2) === 4;\nprint_line(`${divTrunc(nine, 2)}`);\n")
    "function h(n) { return Math.trunc((n) / ( 2)); }\nconst nine = 9;\n\nconsole.log(`${Math.trunc((nine) / ( 2))}`);\n"

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "F1: a Plain parameter given to an owned const"
    "type P = { n: number, tags: string[] };\nfunction f(xs: P[]): i64 {\n  own const ys: P[] = xs;\n  return ys.length;\n}\nprint_line(`${f([])}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(own xs: P[]): i64 {\n  own const ys: P[] = xs;\n  return ys.length;\n}\nprint_line(`${f([])}`);\n"
    "found 3:23 fact left out: `xs` isn't held, so another name may share it, and `ys` would share it too: take it as an `own` parameter (`own xs`), or build a new value from its fields";
  pair "F2: a spread of records that can change"
    "type P = { n: number, tags: string[] };\nfunction f(lent xs: P[]): i64 {\n  own const ys: P[] = [...xs];\n  return ys.length;\n}\nprint_line(`${f([])}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(lent xs: P[]): i64 {\n  own const ys: P[] = [];\n  for (const x of xs) ys.push({ n: x.n, tags: [] });\n  return ys.length;\n}\nprint_line(`${f([])}`);\n"
    "found 3:24 wrong: `...xs` copies items that can change, so `ys` would share them: build a new value from each";
  pair "F3: a Plain array's loop item pushed into an owned one"
    "type P = { n: number, tags: string[] };\nconst xs: P[] = [{ n: 1, tags: [] }];\nown const ys: P[] = [];\nfor (const e of xs) ys.push(e);\nprint_line(`${ys.length}`);\n"
    "type P = { n: number, tags: string[] };\nconst xs: P[] = [{ n: 1, tags: [] }];\nown const ys: P[] = [];\nfor (const e of xs) ys.push({ n: e.n, tags: [] });\nprint_line(`${ys.length}`);\n"
    "found 4:29 fact left out: `e` is an item of `xs`, which isn't held, so `ys` would share it: build a new value from its fields";
  pair "F4: one Plain record pushed into a held array"
    "type P = { n: number, tags: string[] };\nconst q: P = { n: 1, tags: [] };\nown const a: P[] = [];\na.push(q);\nprint_line(`${a.length}`);\n"
    "type P = { n: number, tags: string[] };\nown let q: P = { n: 1, tags: [] };\nown const a: P[] = [];\na.push(own q);\nprint_line(`${a.length}`);\n"
    "found 4:8 fact left out: `q` isn't held, so another name may share it, and `a` would share it too: hold it (`own let q = ...`, with a new value) and hand it over (`own q`), or build a new value from its fields";
  pair "F7: an own result that returns a Plain parameter"
    "type P = { n: number, tags: string[] };\nfunction f(xs: P[]): own P[] {\n  return xs;\n}\nprint_line(`${f([]).length}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(own xs: P[]): own P[] {\n  return xs;\n}\nprint_line(`${f([]).length}`);\n"
    "found 3:10 fact left out: `xs` isn't held, so another name may share it, and this function's `own` result would share it too: take it as an `own` parameter (`own xs`), or build a new value from its fields";
  pair "F8: a Plain let handed to an own parameter"
    "type P = { n: number, tags: string[] };\nfunction g(own xs: P[]): i64 {\n  return xs.length;\n}\nlet a: P[] = [];\nprint_line(`${g(own a)}`);\n"
    "type P = { n: number, tags: string[] };\nfunction g(own xs: P[]): i64 {\n  return xs.length;\n}\nown let a: P[] = [];\nprint_line(`${g(own a)}`);\n"
    "found 6:21 fact left out: `a` isn't held, so another name may share it, and `g`'s parameter `xs` would share it too: hold it (`own let a = ...`, with a new value) and hand it over (`own a`), or build a new value from its fields";
  pair "F9: a spread argument of records that can change"
    "type P = { n: number, tags: string[] };\nfunction f(lent xs: P[]): i64 {\n  own const a: P[] = [];\n  a.push(...xs);\n  return a.length;\n}\nprint_line(`${f([])}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(lent xs: P[]): i64 {\n  own const a: P[] = [];\n  for (const x of xs) a.push({ n: x.n, tags: [] });\n  return a.length;\n}\nprint_line(`${f([])}`);\n"
    "found 4:10 wrong: `...xs` copies items that can change, so `a` would share them: build a new value from each";
  pair "F10: an own result from a call whose result isn't own"
    "type P = { n: number, tags: string[] };\nfunction f(n: i64): own P[] {\n  return n > 0 ? g(n - 1) : [];\n}\nfunction g(n: i64): P[] {\n  return f(n);\n}\nprint_line(`${f(2).length}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(n: i64): own P[] {\n  return n > 0 ? g(n - 1) : [];\n}\nfunction g(n: i64): own P[] {\n  return f(n);\n}\nprint_line(`${f(2).length}`);\n"
    "found 3:18 fact left out: `g`'s result isn't declared new, so this function's `own` result would share it: declare it `): own P[]`";
  pair "an untyped owned record given a Plain name"
    "const shared = [1];\nown const r = { x: shared };\nprint_line(`${r.x.length}`);\n"
    "own const r = { x: [1] };\nprint_line(`${r.x.length}`);\n"
    "found 2:20 fact left out: `shared` isn't held, so another name may share it, and `r` would share it too: hold it (`own let shared = ...`, with a new value) and hand it over (`own shared`), or build a new value from its fields, or type the place it goes if it holds a string or a number";
  pair "a Plain let handed over with own: refused where typed (F8), poisoned where untyped"
    "function keep(own xs: number[][]): i64 {\n  return xs.length;\n}\nlet ys: number[][] = [[1]];\nprint_line(`${keep(own ys)}`);\n"
    "function keep(own xs) {\n  return xs.length;\n}\nlet ys = [[1]];\nprint_line(`${keep(own ys)}`);\n"
    "found 5:24 fact left out: `ys` isn't held, so another name may share it, and `keep`'s parameter `xs` would share it too: hold it (`own let ys = ...`, with a new value) and hand it over (`own ys`), or build a new value from its fields";
  pair "a logical assignment gives an owned name a Plain value"
    "let g = [1];\nown let ys = [2];\nys &&= g;\nprint_line(`${ys.length}`);\n"
    "own let ys = [2];\nys &&= [3];\nprint_line(`${ys.length}`);\n"
    "found 3:8 fact left out: `g` isn't held, so another name may share it, and `ys` would share it too: hold it (`own let g = ...`, with a new value) and hand it over (`own g`), or build a new value from its fields, or type the place it goes if it holds a string or a number";
  pair "an own arrow's result counts as new; a Plain arrow's doesn't"
    "type P = { n: number, tags: string[] };\nconst mk = (): P => ({ n: 1, tags: [] });\nown const ys: P[] = [];\nys.push(mk());\nprint_line(`${ys.length}`);\n"
    "type P = { n: number, tags: string[] };\nconst mk = (): own P => ({ n: 1, tags: [] });\nown const ys: P[] = [];\nys.push(mk());\nprint_line(`${ys.length}`);\n"
    "found 4:9 fact left out: `mk`'s result isn't declared new, so `ys` would share it: declare it `): own P`";
  pair "an own method's result counts as new, but not under a builtin's name"
    "type P = { n: number, tags: string[] };\nclass M {\n  k: number = 0;\n  set(): own P {\n    return { n: this.k, tags: [] };\n  }\n}\nconst m: M = new M();\nown const ys: P[] = [];\nys.push(m.set());\nprint_line(`${ys.length}`);\n"
    "type P = { n: number, tags: string[] };\nclass M {\n  k: number = 0;\n  made(): own P {\n    return { n: this.k, tags: [] };\n  }\n}\nconst m: M = new M();\nown const ys: P[] = [];\nys.push(m.made());\nprint_line(`${ys.length}`);\n"
    "found 10:9 fact left out: `m.set()` isn't a value kava can see is new, so `ys` could share it: build a new value here, or call a declared function whose result is `own`";
  pair "a class that may keep what it is given can't be owned"
    "type P = { n: number, tags: string[] };\nclass Box {\n  items: P[] = [];\n  keep(q: P): void {\n    this.items.push(q);\n  }\n}\nown const boxes: Box[] = [];\nboxes.push(new Box());\nprint_line(`${boxes.length}`);\n"
    "class Box {\n  count: number = 0;\n  bump(): void {\n    this.count += 1;\n  }\n}\nown const boxes: Box[] = [];\nboxes.push(new Box());\nprint_line(`${boxes.length}`);\n"
    "found 9:16 not built yet: `new Box(...)` may keep what it is given, since a field of `Box` can change and its constructor or a method may store into it, and an instance can't be declared new yet, so `boxes` can't take it: keep the instance outside it";
  pair "a Map's entries are each new (the orchestrator's 12-17 decision)"
    "const xs: number[] = [1];\nown const m: Map<string, number[]> = new Map([[\"a\", xs]]);\nprint_line(`${m.size}`);\n"
    "own const m: Map<string, number[]> = new Map([[\"a\", [1]]]);\nprint_line(`${m.size}`);\n"
    "found 2:53 fact left out: `xs` isn't held, so another name may share it, and `m` would share it too: hold it (`own let xs = ...`, with a new value) and hand it over (`own xs`), or build a new value from its fields";
  pair "a loan of a value that can change takes a held one"
    "type P = { n: number, tags: string[] };\nfunction f(lent ps: P[]): i64 {\n  return ps.length;\n}\nconst ps: P[] = [];\nprint_line(`${f(lent ps)}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(lent ps: P[]): i64 {\n  return ps.length;\n}\nown const ps: P[] = [];\nprint_line(`${f(lent ps)}`);\n"
    "found 6:22 fact left out: `ps` isn't held, so another name may share it, and `f`'s parameter `ps` would share it too: hold it (`own const ps = ...`, with a new value) and lend it (`lent ps`)";
  pair "an owned array given another's filter"
    "const zs = [[1]];\nown let ys = [[2]];\nys = zs.filter((z) => z.length > 0);\nprint_line(`${ys.length}`);\n"
    "own let ys = [[2]];\nys = ys.filter((y) => y.length > 0);\nprint_line(`${ys.length}`);\n"
    "found 3:6 fact left out: `zs.filter(a function)` isn't a value kava can see is new, so `ys` could share it: build a new value here, or call a declared function whose result is `own`";
  pair "a store into a held record's field"
    "type P = { n: number, tags: string[] };\nconst t: string[] = [];\nown const q: P = { n: 1, tags: [] };\nq.tags = t;\nprint_line(`${q.tags.length}`);\n"
    "type P = { n: number, tags: string[] };\nown const q: P = { n: 1, tags: [] };\nq.tags = [\"a\"];\nprint_line(`${q.tags.length}`);\n"
    "found 4:10 fact left out: `t` isn't held, so another name may share it, and `q` would share it too: hold it (`own let t = ...`, with a new value) and hand it over (`own t`), or build a new value from its fields";
  pair "a store into a held record's part, from a part of a Plain value"
    "type P = { n: number, tags: string[] };\ntype Q = { inner: P };\nconst other: P = { n: 1, tags: [] };\nown const q: Q = { inner: { n: 2, tags: [] } };\nq.inner.tags = other.tags;\nprint_line(`${q.inner.n}`);\n"
    "type P = { n: number, tags: string[] };\ntype Q = { inner: P };\nconst other: P = { n: 1, tags: [] };\nown const q: Q = { inner: { n: 2, tags: [] } };\nq.inner.tags = [\"a\"];\nprint_line(`${q.inner.n}`);\n"
    "found 5:16 fact left out: `other.tags` is part of a value that isn't held, so `q` would share it: build a new value from its fields";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "A2: a loop's item lent beside its array lent for change"
    "type R = { xs: number[] };\nfunction f(lent r: R, inout g: R[]): void {\n  g.push({ xs: [] });\n}\nfunction h(inout g: R[], i: i64): void {\n  if (i >= 0) g.push({ xs: [] });\n}\nown const grid: R[] = [{ xs: [1] }];\nfor (const r of grid) f(lent r, inout grid);\nprint_line(`${grid.length}`);\n"
    "type R = { xs: number[] };\nfunction f(lent r: R, inout g: R[]): void {\n  g.push({ xs: [] });\n}\nfunction h(inout g: R[], i: i64): void {\n  if (i >= 0) g.push({ xs: [] });\n}\nown const grid: R[] = [{ xs: [1] }];\nconst n: i64 = grid.length;\nfor (let i: i64 = 0; i < n; i++) h(inout grid, i);\nprint_line(`${grid.length}`);\n"
    "found 9:39 wrong: `r` is an item of `grid`, and this call lends for change (`inout grid`): pass `inout grid` and the index, and reach the item inside by a loop that counts to it";
  pair "A2: an item of an item, counted by the outer array"
    "type C = { n: number[] };\nfunction f(lent c: C, inout g: C[][]): void {\n  g.push([]);\n}\nown const grid: C[][] = [[{ n: [1] }]];\ngrid.forEach((row) => row.forEach((c) => f(lent c, inout grid)));\nprint_line(`${grid.length}`);\n"
    "type C = { n: number[] };\nfunction f(lent c: C, inout g: C[][]): void {\n  g.push([]);\n}\nown const grid: C[][] = [[{ n: [1] }]];\nown const other: C[][] = [];\nfor (const row of grid) for (const c of row) f(lent c, inout other);\nprint_line(`${grid.length} ${other.length}`);\n"
    "found 6:58 wrong: `c` is an item of `grid`, and this call lends for change (`inout grid`): pass `inout grid` and the index, and reach the item inside by a loop that counts to it";
  pair "A2: a callback's item lent beside its array lent for change"
    "type R = { xs: number[] };\nfunction f(lent r: R, inout g: R[]): void {\n  g.push({ xs: [] });\n}\nfunction h(inout g: R[], i: i64): void {\n  if (i >= 0) g.push({ xs: [] });\n}\nown const grid: R[] = [{ xs: [1] }];\ngrid.forEach((r) => f(lent r, inout grid));\nprint_line(`${grid.length}`);\n"
    "type R = { xs: number[] };\nfunction f(lent r: R, inout g: R[]): void {\n  g.push({ xs: [] });\n}\nfunction h(inout g: R[], i: i64): void {\n  if (i >= 0) g.push({ xs: [] });\n}\nown const grid: R[] = [{ xs: [1] }];\nconst n: i64 = grid.length;\nfor (let i: i64 = 0; i < n; i++) h(inout grid, i);\nprint_line(`${grid.length}`);\n"
    "found 9:37 wrong: `r` is an item of `grid`, and this call lends for change (`inout grid`): pass `inout grid` and the index, and reach the item inside by a loop that counts to it";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "D1: `lent` on a number parameter"
    "function f(lent n: number): number {\n  return n + 1;\n}\nprint_line(`${f(1)}`);\n"
    "function f(n: number): number {\n  return n + 1;\n}\nprint_line(`${f(1)}`);\n"
    "typing 1:17 wrong: `lent` on `n`, a number, does nothing, since a scalar is copied: drop it, `n: number`";
  pair "D3: `inout` on a number parameter"
    "function f(inout n: number): void {\n  print_line(`${n}`);\n}\nlet x: number = 1;\nf(inout x);\n"
    "function f(n: number): number {\n  return n + 1;\n}\nlet x: number = 1;\nx = f(x);\nprint_line(`${x}`);\n"
    "typing 1:18 wrong: `inout` on `n`, a number, can't reach the caller, since a call can't change a scalar: drop `inout` and return the new value, `f(n: number): number`";
  pair "D5: `own` on an i64 parameter; a string's `own` stays"
    "function f(own n: i64): i64 {\n  return n;\n}\nprint_line(`${f(1)}`);\n"
    "function f(own s: string): i64 {\n  return s.length;\n}\nprint_line(`${f(\"ab\")}`);\n"
    "typing 1:16 wrong: `own` on `n`, an i64, does nothing, since a scalar is copied: drop it, `n: i64`";
  pair "D5: an owned declaration of a declared number"
    "own let x: number = 2.5;\nx = x + 1;\nprint_line(`${x}`);\n"
    "let x: number = 2.5;\nx = x + 1;\nprint_line(`${x}`);\n"
    "typing 1:9 wrong: `own` on `x`, a number, does nothing, since a scalar is copied: drop it, `let x`";
  pair "D5: an owned declaration typed by its value (an integer literal's too, inferred from its uses, Steve 12-20)"
    "const k: number = 1;\nown let x = 2.5;\nprint_line(`${x} ${k}`);\n"
    "const k: number = 1;\nlet n = 0;\nprint_line(`${k}`);\n"
    "typing 2:9 wrong: `own` on `x`, a number, does nothing, since a scalar is copied: drop it, `let x`";
  pair "D2: `lent` on a number argument"
    "function k(lent a) {\n  return 1;\n}\nconst x: number = 1;\nk(lent x);\n"
    "function k(lent a) {\n  return 1;\n}\nconst x: number = 1;\nk(x);\n"
    "typing 5:8 wrong: `lent x` on a number does nothing, since a scalar is copied: drop it, `k(x)`";
  pair "D2s: `lent` on a string item"
    "function k(lent a) {\n  return 1;\n}\nconst names: string[] = [\"a\"];\nk(lent names[0]);\n"
    "function k(lent a) {\n  return 1;\n}\nconst names: string[] = [\"a\"];\nk(names[0]);\n"
    "typing 5:8 wrong: `lent names[0]` lends a string item, which is copied and isn't owned: drop it, `k(names[0])`";
  pair "D4: `inout` on a number `let`"
    "let x: number = 1;\ng(inout x);\nprint_line(`${x}`);\nfunction g(inout v) {\n  print_line(`${v}`);\n}\n"
    "let x: number = 1;\nx = g(x);\nprint_line(`${x}`);\nfunction g(v: number): number {\n  return v + 1;\n}\n"
    "typing 2:9 wrong: `inout x` lends a number for change, which a call can't change: drop `inout` here and on `g`'s parameter, return the new value, and write `x = g(x)`";
  pair "D4c: `inout` on a number `const`; an untyped `const` keeps it (A3's near miss)"
    "const x: number = 1;\ng(inout x);\nfunction g(inout v) {\n  print_line(`${v}`);\n}\n"
    "const xs = [1];\ng(inout xs);\nfunction g(inout v) {\n  v.push(2);\n}\n"
    "typing 2:9 wrong: `inout x` lends a `const` number for change, and nothing can change it: drop `inout` here and on `g`'s parameter";
  pair "D3: `inout` on a string parameter; an array keeps it"
    "function shouted(inout s: string): void {\n  s = s + \"!\";\n}\nlet t: string = \"a\";\nshouted(inout t);\nprint_line(`${t}`);\n"
    "function shouted(inout xs: string[]): void {\n  xs.push(\"!\");\n}\nown let t: string[] = [\"a\"];\nshouted(inout t);\nprint_line(`${t.length}`);\n"
    "typing 1:24 wrong: a string can't be changed in place, and a new value wouldn't reach the caller: drop `inout` and return the new string: `shouted(s: string): string`";
  pair "D3: `inout` on a string parameter, fixed as the message says; a record keeps it"
    "type R = { n: number };\nfunction shouted(inout s: string, inout r: R): void {\n  r.n = r.n + 1;\n}\n"
    "type R = { n: number };\nfunction shouted(s: string, inout r: R): string {\n  r.n = r.n + 1;\n  return s + \"!\";\n}\nown let r: R = { n: 1 };\nlet t: string = \"a\";\nt = shouted(t, inout r);\nprint_line(`${t} ${r.n}`);\n"
    "typing 2:24 wrong: a string can't be changed in place, and a new value wouldn't reach the caller: drop `inout` and return the new string: `shouted(s: string): string`";
  pair "D3: `inout` on a typed string parameter called bare; its fix applied is accepted"
    "function g(inout v: string): void {\n  print_line(`${v}`);\n}\nlet s: string = \"a\";\ng(s);\n"
    "function g(v: string): string {\n  return v + \"!\";\n}\nlet s: string = \"a\";\ns = g(s);\nprint_line(`${s}`);\n"
    "typing 1:18 wrong: a string can't be changed in place, and a new value wouldn't reach the caller: drop `inout` and return the new string: `g(v: string): string`";
  pair "D4: `inout` on a string `let`; an array `let` keeps it"
    "let s: string = \"a\";\ng(inout s);\nprint_line(`${s}`);\nfunction g(inout v) {\n  print_line(`${v}`);\n}\n"
    "own let s: string[] = [\"a\"];\ng(inout s);\nprint_line(`${s.length}`);\nfunction g(inout v: string[]): void {\n  v.push(\"b\");\n}\n"
    "typing 2:9 wrong: `inout s` lends a string for change, which a call can't change: drop `inout` here and on `g`'s parameter, return the new value, and write `s = g(s)`";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "A4: a store into the array while its item is in use"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  xs[0] = { x: 2, tags: [] };\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  print_line(`${p.x}`);\n}\nxs[0] = { x: 2, tags: [] };\n"
    "found 7:3 wrong: this assignment changes `xs` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: the array lent for change while its item is in use"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  bump(inout xs);\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nown const later: P[] = [];\nfor (const p of xs) {\n  print_line(`${p.x}`);\n  bump(inout later);\n}\n"
    "found 7:14 wrong: `inout xs` changes `xs` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: a change in an inner loop that uses the item comes round again"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nconst xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  for (let i: i64 = 0; i < 2; i++) {\n    print_line(`${p.x}`);\n    xs.push({ x: 0, tags: [] });\n  }\n}\n"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nconst xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  print_line(`${p.x}`);\n  for (let i: i64 = 0; i < 2; i++) xs.push({ x: 0, tags: [] });\n}\n"
    "found 9:7 wrong: `push` changes `xs` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: a scalar item is a copy, so its array may change"
    "type P = { x: number, tags: string[] };\nfunction bump(inout ps: P[]): void {\n  ps.push({ x: 0, tags: [] });\n}\nconst xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  xs.pop();\n  print_line(`${p.x}`);\n}\n"
    "const ns: number[] = [1, 2];\nfor (const n of ns) {\n  ns.pop();\n  print_line(`${n}`);\n}\n"
    "found 7:5 wrong: `pop` changes `xs` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  let made = "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\n" in
  let in_main body = made ^ "function main(): void {\n" ^ body ^ "}\nmain();\n" in
  pair "Q8: an own result bound to a plain const"
    (in_main "  const p = made(1);\n  print_line(`${p.tags.length}`);\n")
    (in_main "  own const p = made(1);\n  print_line(`${p.tags.length}`);\n")
    "found 6:13 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, `own const p = ...`";
  pair "Q8: an own result bound to a plain let"
    (in_main "  let p: P = made(1);\n  print_line(`${p.tags.length}`);\n")
    (in_main "  own let p: P = made(1);\n  print_line(`${p.tags.length}`);\n")
    "found 6:14 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, `own let p = ...`";
  pair "Q8: an own result given to a plain let"
    (in_main "  let p: P = { tags: [] };\n  p = made(2);\n  print_line(`${p.tags.length}`);\n")
    (in_main "  own let p: P = { tags: [] };\n  p = made(2);\n  print_line(`${p.tags.length}`);\n")
    "found 7:7 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, declare it `own let p`";
  pair "Q8 comes after the walk's other refusals: a spent name refused first"
    (made ^ "function keep(own ps: P[]): own P[] {\n  return ps;\n}\nfunction main(): void {\n  own const a: P[] = [];\n  const b = keep(own a);\n  print_line(`${a.length} ${b.length}`);\n}\nmain();\n")
    (made ^ "function keep(own ps: P[]): own P[] {\n  return ps;\n}\nfunction main(): void {\n  own const a: P[] = [];\n  own const b = keep(own a);\n  print_line(`${b.length}`);\n}\nmain();\n")
    "found 11:17 `a` is spent: it was handed over at line 10";
  pair "Q8: of two plain names given own results, the first in written order is refused"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nfunction main(): void {\n  let q: P = { tags: [] };\n  const p = made(1);\n  q = made(2);\n  print_line(`${p.tags.length} ${q.tags.length}`);\n}\nmain();\n"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nfunction main(): void {\n  own let q: P = { tags: [] };\n  own const p = made(1);\n  q = made(2);\n  print_line(`${p.tags.length} ${q.tags.length}`);\n}\nmain();\n"
    "found 7:13 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, `own const p = ...`";
  pair "Q8: a closure giving a captured plain let an own result"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nfunction main(): void {\n  let p: P = { tags: [] };\n  const g = (): void => { p = made(3); };\n  g();\n  print_line(`${p.tags.length}`);\n}\nmain();\n"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nfunction main(): void {\n  const g = (): void => {\n    own const p = made(3);\n    print_line(`${p.tags.length}`);\n  };\n  g();\n}\nmain();\n"
    "found 7:31 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, declare it `own let p`";
  pair "Q8: a top-level name is exempt where it is declared, not where it is given a new value"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nlet p = made(1);\np = made(2);\nprint_line(`${p.tags.length}`);\n"
    "type P = { tags: string[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\nown let p = made(1);\np = made(2);\nprint_line(`${p.tags.length}`);\n"
    "found 6:5 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, declare it `own let p`";
  pair "Q8: an arrow function's own result, as a declared function's"
    "type P = { tags: string[] };\nconst made = (n: i64): own P => {\n  return { tags: [String(n)] };\n};\nfunction main(): void {\n  const p = made(1);\n  print_line(`${p.tags.length}`);\n}\nmain();\n"
    "type P = { tags: string[] };\nconst made = (n: i64): own P => {\n  return { tags: [String(n)] };\n};\nfunction main(): void {\n  own const p = made(1);\n  print_line(`${p.tags.length}`);\n}\nmain();\n"
    "found 6:13 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, `own const p = ...`";
  pair "Q8: a top-level declaration is made once, but one in a top-level loop is made each pass"
    (made ^ "for (let i: i64 = 0; i < 2; i++) {\n  const p = made(i);\n  print_line(`${p.tags.length}`);\n}\n")
    (made ^ "const p = made(1);\nprint_line(`${p.tags.length}`);\n")
    "found 6:13 fact left out: `made`'s result is `own`, and the plain name `p` doesn't hold it, so nothing would free it: hold it, `own const p = ...`";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let contains text part =
    let n = String.length part in
    let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
    from 0
  in
  let keep = "function keep(own xs: i64[]): i64 {\n  return xs.length;\n}\nfunction count(lent xs: i64[]): i64 {\n  return xs.length;\n}\n" in
  let declared = "own let g: i64[] = [1, 2];\n" in
  let reader = "function a(): i64 {\n  g.push(9);\n  return g.length;\n}\n" in
  let handovers =
    [ ("bound", "own let h = g;\nprint_line(`${h.length}`);\n", "const n: i64 = count(lent g);\nprint_line(`${n}`);\n");
      ("an own argument", "print_line(`${keep(own g)}`);\n", "print_line(`${count(lent g)}`);\n") ]
  in
  let orders = [ ("declared, read, handed", [ 0; 1; 2 ]); ("declared, handed, read", [ 0; 2; 1 ]); ("read, declared, handed", [ 1; 0; 2 ]) ] in
  List.iter
    (fun (how, handed, lent) ->
      List.iter
        (fun (order_name, order) ->
          let program part = keep ^ String.concat "" (List.map (fun i -> List.nth [ declared; reader; part ] i) order) ^ "print_line(`${a()}`);\n" in
          let got = outcome (program handed) in
          check
            (Printf.sprintf "global loans class: %s, %s, is refused (%s)" how order_name got)
            (String.starts_with ~prefix:"found " got && contains got "`g` is read by the top-level function `a`, a loan for the program's whole run, so it can't be handed over");
          same (Printf.sprintf "global loans class near miss: %s, %s, lent" how order_name) (outcome (program lent)) "accepted")
        orders)
    handovers;
  let returner = "function b(): own i64[] {\n  return g;\n}\n" in
  List.iter
    (fun (order_name, text) ->
      let got = outcome text in
      check
        (Printf.sprintf "global loans class: returned, %s, is refused (%s)" order_name got)
        (String.starts_with ~prefix:"found " got && contains got "`g` is read by the top-level function `b`, a loan for the program's whole run, so it can't be returned"))
    [ ("the function first", returner ^ declared ^ "print_line(`${b().length}`);\n"); ("the variable first", declared ^ returner ^ "print_line(`${b().length}`);\n") ];
  same "global loans: the repro (p03b), the function above the variable"
    (outcome "function a(): i64 { g.push(9); return g.length; }\nown let g: i64[] = [1, 2];\nown let h = g;\nprint_line(`${a()} ${h.length}`);\n")
    "found 3:13 `g` is read by the top-level function `a`, a loan for the program's whole run, so it can't be handed over: lend it (`lent g`), or build a new value from it";
  List.iter
    (fun (order_name, place, text) ->
      same ("global loans: a closure's capture of a loaned variable, " ^ order_name) (outcome text)
        ("found " ^ place ^ " `g` is read by the top-level function `a`, a loan for the program's whole run, so it can't be captured: lend it (`lent g`), or build a new value from it"))
    [ ("the function first (fn_then_cap)", "6:11", declared ^ reader ^ "const f = (): i64 => g.length;\nprint_line(`${a()} ${f()}`);\n");
      ("the closure first (cap_before_fn)", "2:11", declared ^ "const f = (): i64 => g.length;\n" ^ reader ^ "print_line(`${f()} ${a()}`);\n") ];
  same "global loans: an item lent across a call that changes the variable"
    (outcome
       "type R = { s: string, xs: string[] };\nown let g: R[] = [{ s: \"a\", xs: [\"p\"] }, { s: \"b\", xs: [\"q\"] }];\nfunction swap(): void {\n  g[1] = { s: \"z\", xs: [] };\n}\nfunction f(lent it: R): i64 {\n  swap();\n  return it.xs.length;\n}\nprint_line(`${f(lent g[1])}`);\n")
    "found 10:22 `lent g[1]` lends `g` across a call that may reach `swap`, which changes `g` (it reads `g` as a global loan), so the loan could read a value already freed: read `g` by name in the function instead";
  same "global loans: a change through a loop's item counts as a change of the global (R1)"
    (outcome
       "type R = { s: string, xs: string[] };\nown let g: R[] = [{ s: \"a\", xs: [\"p\"] }, { s: \"b\", xs: [\"q\"] }];\nfunction clear(inout r: R): void {\n  r.xs = [\"z\"];\n}\nfunction swap(): void {\n  for (const r of g) {\n    clear(inout r);\n  }\n}\nfunction f(lent xs: string[]): i64 {\n  swap();\n  return xs.length;\n}\nprint_line(`${f(lent g[1].xs)}`);\n")
    "found 15:22 `lent g[1].xs` lends `g` across a call that may reach `swap`, which changes `g` (it reads `g` as a global loan), so the loan could read a value already freed: read `g` by name in the function instead";
  same "global loans: `inout g` to a function that changes g by name too (F3)"
    (outcome (declared ^ "function f(inout xs: i64[]): i64 {\n  g.push(1);\n  xs.push(2);\n  return xs.length;\n}\nprint_line(`${f(inout g)}`);\n"))
    "found 7:23 `inout g` lends `g` across a call that may reach `f`, which changes `g` (it reads `g` as a global loan), so the loan could read a value already freed: read `g` by name in the function instead";
  same "global loans: a function only giving the variable a new value is refused first, by the function rule"
    (outcome (declared ^ "function reset(): void {\n  g = [7];\n}\nfunction f(lent xs: i64[]): i64 {\n  reset();\n  return xs.length;\n}\nprint_line(`${f(lent g)}`);\n"))
    "found 3:3 wrong: `g` is owned by the code around this function, and a function changes nothing it didn't create: give it a new value there, from this function's result (`): own T`), or lend it for change (`inout`) and change it in place";
  same "near miss: global loans: a loan across a call that only reads the variable"
    (outcome (declared ^ "function n(): i64 {\n  return g.length;\n}\nfunction f(lent xs: i64[]): i64 {\n  return xs.length + n();\n}\nprint_line(`${f(lent g)}`);\n"))
    "accepted";
  same "near miss: global loans: two functions read one owned variable, and the top level reads it after them"
    (outcome (declared ^ reader ^ "function b(): i64 {\n  return g.length;\n}\nprint_line(`${a()} ${b()} ${g.length}`);\n"))
    "accepted";
  same "near miss: global loans: the top level gives the variable a new value"
    (outcome (declared ^ reader ^ "g = [5, 6, 7];\nprint_line(`${a()} ${g.length}`);\n"))
    "accepted";
  same "near miss: global loans: a plain top-level variable read by a function is shared freely"
    (outcome "let g: i64[] = [1, 2];\nfunction a(): i64 {\n  const h = g;\n  return h.length;\n}\nconst k = g;\nprint_line(`${a()} ${k.length}`);\n")
    "accepted";
  ()

let () =
  let uses text =
    match Kava_program.owned ~file:"t.kava" text with
    | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why
    | Ok owned ->
      let program = owned.tree.tree in
      let name b = match program.scope with Some { names; base } -> List.nth names (Binding.to_int b - Binding.to_int base) | None -> "?" in
      let words bs = String.concat " " (List.map name bs) in
      let first_function =
        List.find_map (fun (s : Ast.statement) -> match s with Function_declaration { slot = Local { binding; _ }; _ } -> Some binding | _ -> None) program.statements
      in
      let named = Global_uses.named owned.uses in
      let of_f test = match first_function with Some f -> words (List.filter (test f) (Global_uses.function_names owned.uses ~function_binding:f)) | None -> "" in
      Printf.sprintf "named: %s; new values: %s; f reads: %s; f writes: %s" (words named)
        (words (List.filter (Global_uses.is_given_new_value owned.uses) named))
        (of_f (fun f b -> Global_uses.function_reads owned.uses ~function_binding:f b))
        (of_f (fun f b -> Global_uses.function_gives_new_value owned.uses ~function_binding:f b))
  in
  same "global uses: a read, an assignment and a step, in Tree_nodes' order; a compound assignment's target is a new value, not a read; the entry's own write is no function's"
    (uses "let r: i64 = 1;\nlet w: i64 = 2;\nlet s: i64 = 3;\nlet e: i64 = 4;\nfunction f(): void {\n  print_line(`${r}`);\n  w = 5;\n  s++;\n  s += r;\n}\nf();\ne = r + w + s;\nprint_line(`${e}`);\n")
    "named: s r w; new values: s w; f reads: r; f writes: s w";
  same "global uses: a function written inside a top-level function's body is walked with it"
    (uses "let t: i64 = 0;\nfunction f(): void {\n  const g = (): void => {\n    t = 5;\n  };\n  g();\n}\nf();\nprint_line(`${t}`);\n")
    "named: t; new values: t; f reads: ; f writes: t";
  same "global uses: a comparator written at a top-level sort is a function of each backend's tree (Sort_comparators)"
    (uses "const pivot: i64 = 50;\nconst xs: i64[] = [3, 70, 1];\nxs.sort((a, b) => ((a < pivot) === (b < pivot) ? a - b : a < pivot ? 1 : -1));\nfunction f(): i64 {\n  return 1;\n}\nprint_line(`${xs.length} ${f()}`);\n")
    "named: pivot; new values: ; f reads: ; f writes: ";
  same "near miss: global uses: a function written at the top level as a value is no top-level function (closures come later)"
    (uses "let u: i64 = 0;\nconst h = (): void => {\n  u = 1;\n};\nh();\nfunction f(): i64 {\n  return 1;\n}\nprint_line(`${u} ${f()}`);\n")
    "named: ; new values: ; f reads: ; f writes: ";
  same "near miss: global uses: a top-level function a function calls is no variable"
    (uses "function f(): i64 {\n  return g();\n}\nfunction g(): i64 {\n  return 1;\n}\nprint_line(`${f()}`);\n")
    "named: ; new values: ; f reads: ; f writes: "

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let made =
    "type P = { tags: string[] };\ntype W = { p: P, n: number };\ntype H = { ps: P[] };\nfunction made(n: i64): own P {\n  return { tags: [String(n)] };\n}\n"
  in
  let in_main body = made ^ "function main(): void {\n" ^ body ^ "}\nmain();\n" in
  let contains text part =
    let n = String.length part in
    let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
    from 0
  in
  let places =
    [
      ("an array literal given to a plain const",
       "  const xs: P[] = [made(1)];\n  print_line(`${xs.length}`);\n",
       "  own const xs: P[] = [made(1)];\n  print_line(`${xs.length}`);\n");
      ("a plain record literal's field",
       "  const w: W = { p: made(1), n: 0 };\n  print_line(`${w.n}`);\n",
       "  own const w: W = { p: made(1), n: 0 };\n  print_line(`${w.n}`);\n");
      ("a record literal inside an array literal",
       "  const ws: W[] = [{ p: made(1), n: 0 }];\n  print_line(`${ws.length}`);\n",
       "  own const ws: W[] = [{ p: made(1), n: 0 }];\n  print_line(`${ws.length}`);\n");
      ("an array literal given to a plain let",
       "  let xs: P[] = [];\n  xs = [made(1)];\n  print_line(`${xs.length}`);\n",
       "  own let xs: P[] = [];\n  xs = [made(1)];\n  print_line(`${xs.length}`);\n");
      ("a field store",
       "  const w: W = { p: { tags: [] }, n: 0 };\n  w.p = made(1);\n  print_line(`${w.n}`);\n",
       "  own const w: W = { p: { tags: [] }, n: 0 };\n  w.p = made(1);\n  print_line(`${w.n}`);\n");
      ("an item store",
       "  const xs: P[] = [{ tags: [] }];\n  xs[0] = made(1);\n  print_line(`${xs.length}`);\n",
       "  own const xs: P[] = [{ tags: [] }];\n  xs[0] = made(1);\n  print_line(`${xs.length}`);\n");
      ("a push",
       "  const xs: P[] = [];\n  xs.push(made(1));\n  print_line(`${xs.length}`);\n",
       "  own const xs: P[] = [];\n  xs.push(made(1));\n  print_line(`${xs.length}`);\n");
      ("an unshift",
       "  const xs: P[] = [];\n  xs.unshift(made(1));\n  print_line(`${xs.length}`);\n",
       "  own const xs: P[] = [];\n  xs.unshift(made(1));\n  print_line(`${xs.length}`);\n");
      ("a Map's set",
       "  const m: Map<string, P> = new Map();\n  m.set(\"a\", made(1));\n  print_line(`${m.size}`);\n",
       "  own const m: Map<string, P> = new Map();\n  m.set(\"a\", made(1));\n  print_line(`${m.size}`);\n");
      ("a conditional in a record literal's field",
       "  const b: boolean = true;\n  const w: W = { p: b ? made(1) : made(0), n: 0 };\n  print_line(`${w.n}`);\n",
       "  const b: boolean = true;\n  own const w: W = { p: b ? made(1) : made(0), n: 0 };\n  print_line(`${w.n}`);\n");
      ("a conditional bound to a plain name",
       "  const b: boolean = true;\n  const p: P = b ? made(1) : made(0);\n  print_line(`${p.tags.length}`);\n",
       "  const b: boolean = true;\n  own const p: P = b ? made(1) : made(0);\n  print_line(`${p.tags.length}`);\n");
      ("a record literal pushed",
       "  const ws: W[] = [];\n  ws.push({ p: made(1), n: 0 });\n  print_line(`${ws.length}`);\n",
       "  own const ws: W[] = [];\n  ws.push({ p: made(1), n: 0 });\n  print_line(`${ws.length}`);\n");
      ("a push into a plain record's part",
       "  const h: H = { ps: [] };\n  h.ps.push(made(1));\n  print_line(`${h.ps.length}`);\n",
       "  own const h: H = { ps: [] };\n  h.ps.push(made(1));\n  print_line(`${h.ps.length}`);\n");
    ]
  in
  List.iter
    (fun (name, refused, held) ->
      let got = outcome (in_main refused) in
      check ("Q8 class: " ^ name ^ " is refused as an own result no owner holds (" ^ got ^ ")")
        (String.starts_with ~prefix:"found " got && contains got "`made`'s result is `own`" && contains got "so nothing would free it");
      same ("Q8 class near miss: " ^ name ^ ", held") (outcome (in_main held)) "accepted")
    places;
  same "Q8: an own result in a literal given to a plain name"
    (outcome (in_main "  const w: W = { p: made(1), n: 0 };\n  print_line(`${w.n}`);\n"))
    "found 8:21 fact left out: `made`'s result is `own`, put in the literal given to the plain name `w`, which doesn't hold it, so nothing would free it: hold it, `own const w = ...`";
  same "Q8: an own result pushed into what no owner holds"
    (outcome (in_main "  const xs: P[] = [];\n  xs.push(made(1));\n  print_line(`${xs.length}`);\n"))
    "found 9:11 fact left out: `made`'s result is `own`, and it is put in `xs`, which no `own` name holds, so nothing would free it: hold it, declare `xs` with `own` (`own const xs = ...`)";
  same "Q8: an own result stored in a plain parameter's field"
    (outcome (made ^ "function put(w: W): void {\n  w.p = made(1);\n}\n"))
    "found 8:9 fact left out: `made`'s result is `own`, and it is put in `w`, which no `own` name holds, so nothing would free it: hold it, take it as `inout w`";
  same "Q8: an own result pushed into a class's field from its constructor"
    (outcome (made ^ "class C {\n  ps: P[] = [];\n  constructor() {\n    this.ps.push(made(1));\n  }\n}\nfunction main(): void {\n  const c = new C();\n  print_line(`${c.ps.length}`);\n}\nmain();\n"))
    "found 10:18 fact left out: `made`'s result is `own`, and it is put in `this.ps`, which no `own` name holds, so nothing would free it: a class's field can't hold an `own` result: build the value here instead, a literal of its fields";
  same "near miss: Q8: a class's field given a literal, as the fix says"
    (outcome (made ^ "class C {\n  ps: P[] = [];\n  constructor() {\n    this.ps.push({ tags: [\"1\"] });\n  }\n}\nfunction main(): void {\n  const c = new C();\n  print_line(`${c.ps.length}`);\n}\nmain();\n"))
    "accepted";
  same "near miss: Q8: a parameter lent for change holds it"
    (outcome (made ^ "function put(inout w: W): void {\n  w.p = made(1);\n}\n"))
    "accepted";
  same "Q8: a top-level plain declaration's literal is made once"
    (outcome (made ^ "const xs: P[] = [made(1)];\nprint_line(`${xs.length}`);\n"))
    "accepted";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  let in_main loop = "type R = { n: number, parts: number[][] };\nfunction main(): void {\n  own let a: R = { n: 0, parts: [[1, 2]] };\n  own let b: R = { n: 0, parts: [[3, 4]] };\n  let t: number = 0;\n" ^ loop ^ "  print_line(`${t} ${a.parts.length} ${b.parts.length}`);\n}\nmain();\n" in
  pair "F1: a store into an arm's part while a conditional walks it"
    (in_main "  for (const p of (t > 0 ? a.parts : b.parts)) {\n    a.parts = [[5, 6]];\n    t = t + p[0];\n  }\n")
    (in_main "  for (const p of (t > 0 ? a.parts : b.parts)) {\n    a = { n: 1, parts: [[5, 6]] };\n    t = t + p[0];\n  }\n")
    "found 7:5 wrong: this assignment changes `(t > 0) ? a.parts : b.parts` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "F1: a push into a conditional's part, through a member of the conditional"
    (in_main "  for (const p of (t > 0 ? a : b).parts) {\n    b.parts.push([7, 8]);\n    t = t + p[0];\n  }\n")
    (in_main "  if (t > 0) {\n    for (const p of a.parts) t = t + p[0];\n  } else {\n    for (const p of b.parts) t = t + p[0];\n  }\n  b.parts.push([7, 8]);\n")
    "found 7:12 wrong: `push` changes `((t > 0) ? a : b).parts` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "fill puts one value in every item"
    "type P = { n: number, tags: string[] };\nown const xs: P[] = [{ n: 1, tags: [] }];\nxs.fill({ n: 0, tags: [] });\nprint_line(`${xs.length}`);\n"
    "own const ns: number[] = [1, 2];\nns.fill(0);\nprint_line(`${ns.length}`);\n"
    "found 3:8 wrong: `fill` puts one value in every item of `xs`, so its items would share it: push a new value for each item instead";
  pair "a Set's add is a store"
    "own const s = new Set();\nconst a = [1];\ns.add(a);\nprint_line(`${s.size}`);\n"
    "own const s = new Set();\ns.add([1]);\nprint_line(`${s.size}`);\n"
    "found 3:7 fact left out: `a` isn't held, so another name may share it, and `s` would share it too: hold it (`own let a = ...`, with a new value) and hand it over (`own a`), or build a new value from its fields, or type the place it goes if it holds a string or a number";
  pair "unshift is a store"
    "type P = { n: number, tags: string[] };\nconst q: P = { n: 1, tags: [] };\nown const xs: P[] = [];\nxs.unshift(q);\nprint_line(`${xs.length}`);\n"
    "type P = { n: number, tags: string[] };\nown const xs: P[] = [];\nxs.unshift({ n: 1, tags: [] });\nprint_line(`${xs.length}`);\n"
    "found 4:12 fact left out: `q` isn't held, so another name may share it, and `xs` would share it too: hold it (`own let q = ...`, with a new value) and hand it over (`own q`), or build a new value from its fields";
  pair "an index store is a store"
    "type P = { n: number, tags: string[] };\nconst q: P = { n: 1, tags: [] };\nown const xs: P[] = [{ n: 2, tags: [] }];\nxs[0] = q;\nprint_line(`${xs.length}`);\n"
    "type P = { n: number, tags: string[] };\nown const xs: P[] = [{ n: 2, tags: [] }];\nxs[0] = { n: 1, tags: [] };\nprint_line(`${xs.length}`);\n"
    "found 4:9 fact left out: `q` isn't held, so another name may share it, and `xs` would share it too: hold it (`own let q = ...`, with a new value) and hand it over (`own q`), or build a new value from its fields";
  pair "an inout loan of a value that can change takes a held one"
    "type P = { n: number, tags: string[] };\nfunction f(inout ps: P[]): void {\n  ps.push({ n: 1, tags: [] });\n}\nconst ps: P[] = [];\nf(inout ps);\nprint_line(`${ps.length}`);\n"
    "type P = { n: number, tags: string[] };\nfunction f(inout ps: P[]): void {\n  ps.push({ n: 1, tags: [] });\n}\nown const ps: P[] = [];\nf(inout ps);\nprint_line(`${ps.length}`);\n"
    "found 6:9 fact left out: `ps` isn't held, so another name may share it, and `f`'s parameter `ps` would share it too: hold it (`own const ps = ...`, with a new value) and lend it (`inout ps`)";
  pair "a take from a Plain array isn't new"
    "const zs = [[1]];\nown const xs = [];\nxs.push(zs.take(0));\nprint_line(`${xs.length}`);\n"
    "own const zs = [[1]];\nown const xs = [];\nxs.push(zs.take(0));\nprint_line(`${xs.length}`);\n"
    "found 3:9 fact left out: `zs.take(0)` is part of a value that isn't held, so `xs` would share it: build a new value from its fields";
  pair "Array.from's answer is new by its callback"
    "const xs = [[1]];\nown const ys = Array.from(xs);\nprint_line(`${ys.length}`);\n"
    "own const ys = Array.from([1, 2], () => [0]);\nprint_line(`${ys.length}`);\n"
    "found 2:16 fact left out: `Array.from(xs)` isn't a value kava can see is new, so `ys` could share it: build a new value here, or call a declared function whose result is `own`";
  pair "a spread inside a new Map's entries"
    "const es = [[\"a\", [1]]];\nown const m = new Map([...es]);\nprint_line(`${m.size}`);\n"
    "own const m = new Map([[\"a\", [1]]]);\nprint_line(`${m.size}`);\n"
    "found 2:24 wrong: `...es` copies entries that can change, so `m` would share them: write each entry in place";
  pair "a class field given a value that can change, with no constructor"
    "const SHARED: number[] = [1];\nclass Box {\n  items: number[] = SHARED;\n}\nown const boxes: Box[] = [];\nboxes.push(new Box());\nprint_line(`${boxes.length}`);\n"
    "class Box {\n  count: number = 0;\n}\nown const boxes: Box[] = [];\nboxes.push(new Box());\nprint_line(`${boxes.length}`);\n"
    "found 6:16 not built yet: `new Box(...)` may keep what it is given, since a field of `Box` can change and its constructor or a method may store into it, and an instance can't be declared new yet, so `boxes` can't take it: keep the instance outside it";
  pair "a program's method named like a builtin's copy is no copy"
    "class Bag {\n  kept: number[] = [];\n  slice(): number[] {\n    return this.kept;\n  }\n}\nconst b: Bag = new Bag();\nown const ys: number[] = b.slice();\nprint_line(`${ys.length}`);\n"
    "class Bag {\n  kept: number[] = [];\n  slice(): number[] {\n    return this.kept;\n  }\n}\nconst b: Bag = new Bag();\nconst ks: number[] = b.kept;\nown const ys: number[] = ks.slice(0, ks.length);\nprint_line(`${ys.length}`);\n"
    "found 8:26 fact left out: `b.slice()` isn't a value kava can see is new, so `ys` could share it: build a new value here, or call a declared function whose result is `own`";
  pair "a typed value into an untyped place is held to F8"
    "function keep(own xs) {\n  return xs.length;\n}\nlet ys: number[][] = [[1]];\nprint_line(`${keep(own ys)}`);\n"
    "function keep(own xs) {\n  return xs.length;\n}\nlet ys = [[1]];\nprint_line(`${keep(own ys)}`);\n"
    "found 5:24 fact left out: `ys` isn't held, so another name may share it, and `keep`'s parameter `xs` would share it too: hold it (`own let ys = ...`, with a new value) and hand it over (`own ys`), or build a new value from its fields, or type the place it goes if it holds a string or a number";
  pair "A2: an item of a container handed over with own"
    "type R = { xs: number[] };\nfunction f(lent r: R, own g: R[]): i64 {\n  return g.length;\n}\nown const grid: R[] = [{ xs: [1] }];\ngrid.forEach((r) => print_line(`${f(lent r, own grid)}`));\n"
    "type R = { xs: number[] };\nfunction f(lent r: R, own g: R[]): i64 {\n  return g.length;\n}\nown const a: R = { xs: [1] };\nown const other: R[] = [];\nprint_line(`${f(lent a, own other)}`);\n"
    "found 6:49 wrong: `r` is an item of `grid`, and this call hands over (`own grid`): pass `inout grid` and the index, and reach the item inside by a loop that counts to it";
  pair "A2 the other way: an item lent for change beside its container"
    "type R = { xs: number[] };\nfunction f(inout r: R, lent g: R[]): void {\n  r.xs.push(1);\n}\nown const grid: R[] = [{ xs: [1] }];\ngrid.forEach((r) => f(inout r, lent grid));\n"
    "type R = { xs: number[] };\nfunction f(inout r: R, lent g: R[]): void {\n  r.xs.push(1);\n}\nown const grid: R[] = [{ xs: [1] }];\nown const other: R[] = [];\nfor (const r of grid) f(inout r, lent other);\n"
    "found 6:29 wrong: `r` is an item of `grid`, and this call lends for change (`inout r`): pass `inout grid` and the index, and reach the item inside by a loop that counts to it";
  pair "D2 on an item: f(lent ns[k])"
    "function k(lent a) {\n  return 1;\n}\nconst ns: number[] = [1];\nk(lent ns[0]);\n"
    "function k(lent a) {\n  return 1;\n}\nconst ns: number[] = [1];\nk(ns[0]);\n"
    "typing 5:8 wrong: `lent ns[0]` on a number does nothing, since a scalar is copied: drop it, `k(ns[0])`";
  pair "D2 on a field: f(lent p.x)"
    "type Q = { x: number };\nfunction k(lent a) {\n  return 1;\n}\nconst p: Q = { x: 1 };\nk(lent p.x);\n"
    "type Q = { x: number };\nfunction k(lent a) {\n  return 1;\n}\nconst p: Q = { x: 1 };\nk(p.x);\n"
    "typing 6:8 wrong: `lent p.x` on a number does nothing, since a scalar is copied: drop it, `k(p.x)`";
  pair "D2 on a call: f(lent g())"
    "function g(): number {\n  return 1;\n}\nfunction k(lent a) {\n  return 1;\n}\nk(lent g());\n"
    "function g(): number {\n  return 1;\n}\nfunction k(lent a) {\n  return 1;\n}\nk(g());\n"
    "typing 7:8 wrong: `lent g()` on a number does nothing, since a scalar is copied: drop it, `k(g())`";
  pair "D5 on a result: ): own number"
    "function g(): own number {\n  return 1;\n}\nprint_line(`${g()}`);\n"
    "function g(): number {\n  return 1;\n}\nprint_line(`${g()}`);\n"
    "typing 1:1 wrong: `own` on a result of a number does nothing, since a scalar is copied: drop it, `): number`";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let g = "function g(a: i64[], b: i64[]): i64 {\n  b.push(1);\n  return a.length;\n}\n" in
  same "one array given twice is refused at the second"
    (outcome (g ^ "const xs: i64[] = [1];\nprint_line(`${g(xs, xs)}`);\n"))
    "typing 6:21 type: `g` is given one array twice: `xs` (its parameter `b`) is, holds or is part of `xs` (its parameter `a`): give the call two arrays, copying one (`[...xs]`), or give it one";
  same "near miss: two arrays" (outcome (g ^ "const xs: i64[] = [1];\nconst ys: i64[] = [2];\nprint_line(`${g(xs, ys)}`);\n")) "accepted";
  same "near miss: a copy" (outcome (g ^ "const xs: i64[] = [1];\nprint_line(`${g(xs, [...xs])}`);\n")) "accepted";
  let h = "type R = { items: i64[] };\nfunction h(r: R, b: i64[]): i64 {\n  b.push(1);\n  return r.items.length;\n}\n" in
  same "a record and the array it holds are one array"
    (outcome (h ^ "const r: R = { items: [1] };\nprint_line(`${h(r, r.items)}`);\n"))
    "typing 7:20 type: `h` is given one array twice: `r.items` (its parameter `b`) is, holds or is part of `r` (its parameter `r`): give the call two arrays, copying one (`[...xs]`), or give it one";
  let rows = "function rows(lent a: i64[], lent b: i64[]): i64 {\n  return a.length + b.length;\n}\nown const grid: i64[][] = [[1], [2]];\n" in
  same "near miss: two items of one array, their keys unknown" (outcome (rows ^ "print_line(`${rows(lent grid[0], lent grid[1])}`);\n")) "accepted";
  same "near miss: a record of numbers given twice holds no array"
    (outcome "type V = { x: number, y: number };\nfunction dot(a: V, b: V): number {\n  return a.x * b.x + a.y * b.y;\n}\nconst v: V = { x: 1, y: 2 };\nprint_line(`${dot(v, v)}`);\n")
    "accepted";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "R1: a bare item read passed to a lent parameter"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(xs[0])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "typing 9:19 fact left out: `xs[0]`: an item read of a { x: number, tags: number[] }[] would share the item, which can change: lend it to the call, `lent xs[0]`";
  pair "R1: a bare item read anywhere else"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nconst ys: V[] = [{ x: 1, tags: [] }];\nconst a = ys[0];\nprint_line(`${a.x}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nconst ys: V[] = [{ x: 1, tags: [] }];\nfor (const a of ys) print_line(`${a.x}`);\n"
    "typing 9:11 fact left out: `ys[0]`: an item read of a { x: number, tags: number[] }[] would share the item, which can change: pass it straight to a function's `lent` parameter (`f(lent ys[0])`), or loop with `for (const item of ...)`, where each item is lent in place";
  pair "R4: a closure in the call names the root; two loans and a length beside one compose"
    "function c(lent a, g) {\n  return a.length + g();\n}\nown const xs = [[1], [2]];\nprint_line(`${c(lent xs[0], () => xs.length)}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${f(lent xs[0], lent xs[1])} ${one(lent xs[0])} ${xs.length}`);\n"
    "found 5:29 wrong: `lent xs[0]` lends `xs` to this call, and a closure in the call names it, so could change it during the call: read what the closure needs before the call, and pass that";
  pair "R4: the array lent for change beside a loan"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction g(lent a: V, inout b: V[]): void {\n  b.push({ x: a.x, tags: [] });\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\ng(lent xs[0], inout xs);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction g(lent a: V, inout b: V[]): void {\n  b.push({ x: a.x, tags: [] });\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nown const ys: V[] = [];\ng(lent xs[0], inout ys);\n"
    "found 12:21 wrong: `lent xs[0]` lends `xs` to this call, and `inout xs` would change it during the call: make the change in a statement of its own, before or after the call";
  pair "R4: a changing method in the call"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${h(lent xs[0], xs.push({ x: 3, tags: [] }))}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nconst n: i64 = xs.push({ x: 3, tags: [] });\nprint_line(`${h(lent xs[0], n)}`);\n"
    "found 12:31 wrong: `lent xs[0]` lends `xs` to this call, and `push` would change it during the call: make the change in a statement of its own, before or after the call";
  pair "R4: a change in the loan's own index"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction k(inout b: V[]): i64 {\n  return 0;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[k(inout xs)])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction k(inout b: V[]): i64 {\n  return 0;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nconst i: i64 = k(inout xs);\nprint_line(`${one(lent xs[i])}`);\n"
    "found 12:35 wrong: `lent xs[k(xs)]` lends `xs` to this call, and `inout xs` would change it during the call: make the change in a statement of its own, before or after the call";
  pair "R2: the root is a Plain local"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nconst xs: V[] = [{ x: 1, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 9:24 fact left out: `lent xs[0]` reaches into `xs`, which isn't held, so nothing keeps it unchanged during the call: declare it `own const xs` with a new value";
  pair "R2: the root is a Plain parameter"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction m(ws: V[]): number {\n  return one(lent ws[0]);\n}\nprint_line(`${m([{ x: 1, tags: [] }])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction m(lent ws: V[]): number {\n  return one(lent ws[0]);\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${m(lent xs)}`);\n"
    "found 9:19 fact left out: `lent ws[0]` reaches into `ws`, which isn't held, so nothing keeps it unchanged during the call: take it as `lent ws` (`inout ws` if this function changes it)";
  pair "R3: a Plain parameter takes no loan"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction p(a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${p(lent xs[0])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 12:22 fact left out: `p`'s parameter `a` isn't `lent`, so it may keep `xs[0]`: declare it `lent a`";
  pair "R3o: an own parameter takes no loan"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction p(own a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${p(lent xs[0])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 12:22 wrong: `p`'s parameter `a` takes what it is given, and `lent xs[0]` only lends it: take the item out, `xs.take(k)`";
  pair "R3i: an inout parameter takes no item loan"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction p(inout a: V): void {\n  a.tags.push(1);\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\np(lent xs[0]);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 12:8 not built yet: `p`'s parameter `a` changes what it is lent, and an item can't be lent for change yet: pass `inout xs` and the index";
  pair "R7: a method callee takes no item loan"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nconst o = { m: function (a) { return 1; } };\nprint_line(`${o.m(lent xs[0])}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 10:24 not built yet: `lent xs[0]` goes to `o.m`, and only a declared function's `lent` parameter takes a loan of an item yet: call a declared function whose parameter is `lent`";
  pair "R9: a Map's value isn't lent"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const m: Map<string, V> = new Map();\nprint_line(`${one(lent m.get(\"a\"))}`);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction inMap(lent m: Map<string, V>, key: string): number {\n  return 0;\n}\nown const m: Map<string, V> = new Map();\nprint_line(`${inMap(lent m, \"a\")}`);\n"
    "found 9:24 not built yet: `lent m.get(\"a\")` lends a Map's value, which kava can't lend yet: lend the Map (`lent m`) and pass the key";
  pair "R10: a callback's item as root"
    "type W = { vs: V[] };\ntype V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const ws: W[] = [{ vs: [{ x: 1, tags: [] }] }];\nws.forEach((w) => print_line(`${one(lent w.vs[0])}`));\n"
    "type W = { vs: V[] };\ntype V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const ws: W[] = [{ vs: [{ x: 1, tags: [] }] }];\nfor (const w of ws) print_line(`${one(lent w.vs[0])}`);\n"
    "found 10:42 not built yet: `w` is a callback's item of `ws`, which kava can't lend from yet: loop by index, `f(lent ws[i]...)`";
  pair "a field loan's root is held (open question 2), and an index then a field is lent"
    "type H = { v: V };\ntype V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nconst h: H = { v: { x: 1, tags: [] } };\nprint_line(`${one(lent h.v)}`);\n"
    "type H = { v: V };\ntype HS = { hs: H[] };\ntype V = { x: number, tags: number[] };\nfunction f(lent a: V, lent b: V): number {\n  return a.x + b.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const s: HS = { hs: [{ v: { x: 1, tags: [] } }] };\nprint_line(`${one(lent s.hs[0].v)}`);\n"
    "found 10:24 fact left out: `lent h.v` reaches into `h`, which isn't held, so nothing keeps it unchanged during the call: declare it `own const h` with a new value";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "A4: a for-of over a Map's value, changed through get"
    "type P = { x: number, tags: string[] };\nown const m: Map<string, P[]> = new Map();\nm.set(\"a\", [{ x: 1, tags: [] }]);\nfor (const p of m.get(\"a\")) {\n  m.get(\"a\").push({ x: 2, tags: [] });\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\nown const m: Map<string, P[]> = new Map();\nm.set(\"a\", [{ x: 1, tags: [] }]);\nfor (const p of m.get(\"a\")) {\n  print_line(`${p.x}`);\n}\nm.get(\"a\").push({ x: 2, tags: [] });\n"
    "found 5:13 wrong: `push` changes `m.get(\"a\")` while its item `p` is still in use (line 6): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: an item passed to a call stays in use until the call ends"
    "type P = { x: number, tags: string[] };\nfunction show(lent a: P, n: i64): void {\n  print_line(`${a.x} ${n}`);\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) show(lent p, xs.push({ x: 2, tags: [] }));\n"
    "type P = { x: number, tags: string[] };\nfunction show(lent a: P, n: i64): void {\n  print_line(`${a.x} ${n}`);\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  show(lent p, 0);\n  xs.push({ x: 2, tags: [] });\n}\n"
    "found 6:36 wrong: `push` changes `xs` while its item `p` is still in use (line 6): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: a program's method that stores into this changes its receiver"
    "type P = { x: number, tags: string[] };\nclass Bag {\n  ps: P[] = [];\n  grow(): void {\n    this.ps.push({ x: 0, tags: [] });\n  }\n}\nconst b: Bag = new Bag();\nfor (const p of b.ps) {\n  b.grow();\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\nclass Bag {\n  ps: P[] = [];\n  grow(): void {\n    this.ps.push({ x: 0, tags: [] });\n  }\n}\nconst b: Bag = new Bag();\nfor (const p of b.ps) {\n  print_line(`${p.x}`);\n  b.grow();\n}\n"
    "found 10:4 wrong: `grow` changes `b.ps` while its item `p` is still in use (line 11): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: the array passed bare to a parameter with no type"
    "type P = { x: number, tags: string[] };\nfunction bump(ps) {\n  ps.pop();\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  bump(xs);\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\nfunction count(lent ps: P[]): i64 {\n  return ps.length;\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  print_line(`${count(lent xs)}`);\n  print_line(`${p.x}`);\n}\n"
    "found 7:8 wrong: passing `xs` to `bump`, whose parameter has no type and may change it, changes `xs` while its item `p` is still in use (line 8): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: a call by a text key changes the array"
    "const xs = [[1]];\nfor (const p of xs) {\n  xs[\"pop\"]();\n  print_line(`${p.length}`);\n}\n"
    "const xs = [[1]];\nfor (const p of xs) {\n  print_line(`${p.length}`);\n  xs[\"pop\"]();\n}\n"
    "found 3:5 wrong: `pop` changes `xs` while its item `p` is still in use (line 4): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4: an optional call changes the array"
    "const xs = [[1]];\nfor (const p of xs) {\n  xs?.pop();\n  print_line(`${p.length}`);\n}\n"
    "const xs = [[1]];\nconst ys = [[2]];\nfor (const p of xs) {\n  ys?.pop();\n  print_line(`${p.length}`);\n}\n"
    "found 3:5 wrong: `pop` changes `xs` while its item `p` is still in use (line 4): make the change after the loop, or keep what you need of `p` in a new value before it";
  pair "A4 near misses: a sibling field's store, a Map walk by its key, a nested walk, break and continue, the name given a new value"
    "type P = { x: number, tags: string[] };\ntype S = { players: P[], keeper: string };\nown const s: S = { players: [{ x: 1, tags: [] }], keeper: \"\" };\nfor (const p of s.players) {\n  s.players.pop();\n  print_line(`${p.x}`);\n}\n"
    "type P = { x: number, tags: string[] };\ntype S = { players: P[], keeper: string };\nown const s: S = { players: [{ x: 1, tags: [] }], keeper: \"\" };\nfor (const p of s.players) {\n  s.keeper = \"k\";\n  print_line(`${p.x}`);\n}\nown const m: Map<string, P> = new Map();\nm.set(\"a\", { x: 1, tags: [] });\nfor (const [k] of m) {\n  m.set(\"b\", { x: 2, tags: [] });\n  print_line(\"key\");\n}\nown const xs: P[] = [{ x: 1, tags: [] }];\nfor (const p of xs) {\n  for (const q of xs) {\n    if (q.x > 5) break;\n    if (p.x > 5) continue;\n    print_line(`${p.x + q.x}`);\n  }\n}\nown let ws: P[] = [{ x: 1, tags: [] }];\nfor (const w of ws) {\n  ws = [];\n  print_line(`${w.x}`);\n}\n"
    "found 5:12 wrong: `pop` changes `s.players` while its item `p` is still in use (line 6): make the change after the loop, or keep what you need of `p` in a new value before it";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "R5a: a loan given a name"
    "type V = { x: number, tags: number[] };\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nconst w = lent xs[0];\nprint_line(`${w.x}`);\n"
    "type V = { x: number, tags: number[] };\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "reader 6:11 not built yet: a loan can't be given a name yet: pass `lent xs[k]` straight to a function's `lent` parameter, and write a helper with `lent` parameters where it is read twice";
  pair "R5b: a loan returned"
    "type V = { x: number, tags: number[] };\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction first(lent ws: V[]): V {\n  return lent ws[0];\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${first(lent xs).x}`);\n"
    "type V = { x: number, tags: number[] };\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction first(lent ws: V[]): number {\n  return one(lent ws[0]);\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${first(lent xs)}`);\n"
    "reader 6:10 wrong: a loan lives only for its call, so it can't be returned, stored, written in a literal or used as an operand: pass the loan to a function, and build a new value there";
  pair "R8: a loan read with ?."
    "function one(lent a) {\n  return a.length;\n}\nown const xs = [[1]];\nprint_line(`${one(lent xs?.[0])}`);\n"
    "function one(lent a) {\n  return a.length;\n}\nown const xs = [[1]];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 5:24 wrong: `lent xs?.[0]` reads its array with `?.`: write `lent xs[k]`, since a typed array is never `undefined`";
  pair "a loan inside another call's argument, and an item of an item, compose"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, b: number): number {\n  return a.x + b;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nfunction h(lent a: V, inout g: V[][]): void {\n  g.push([]);\n}\nown const grid: V[][] = [[{ x: 1, tags: [] }]];\nh(lent grid[0][0], inout grid);\n"
    "type V = { x: number, tags: number[] };\nfunction f(lent a: V, b: number): number {\n  return a.x + b;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nown const grid: V[][] = [[{ x: 1, tags: [] }]];\nprint_line(`${f(lent xs[0], one(lent xs[1]))} ${one(lent grid[0][0])}`);\n"
    "found 12:26 wrong: `lent grid[0][0]` lends `grid` to this call, and `inout grid` would change it during the call: make the change in a statement of its own, before or after the call";
  ()

let () =
  let outcome text =
    match Kava_program.typed ~file:"t.kava" text with
    | Ok _ -> "accepted"
    | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  in
  let pair name refused fixed expected =
    same name (outcome refused) expected;
    same ("near miss: " ^ name) (outcome fixed) "accepted"
  in
  pair "B's freeze: the root changed through its loop item"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nfor (const r of xs) print_line(`${h(lent xs[0], r.tags.push(1))}`);\n"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nown const ys: V[] = [{ x: 1, tags: [] }];\nfor (const r of ys) print_line(`${h(lent xs[0], r.tags.push(1))}`);\n"
    "found 9:55 wrong: `lent xs[0]` lends `xs` to this call, and `push` would change it during the call: make the change in a statement of its own, before or after the call";
  pair "B: a loan inside a callback reaches a root that isn't the callback's"
    "function h(lent a, n) {\n  return a.length + n;\n}\nown const xs = [[1], [2]];\nxs.forEach((r) => print_line(`${h(lent xs[0], r.push(1))}`));\n"
    "function h(lent a, n) {\n  return a.length + n;\n}\nown const xs = [[1], [2]];\nxs.forEach((r) => print_line(`${r.length}`));\nprint_line(`${h(lent xs[0], 1)}`);\n"
    "found 5:40 fact left out: `lent xs[0]` reaches into `xs`, which isn't this function's: pass it to this function as a `lent` or `inout` parameter";
  pair "B: a loan where the callee takes no parameter"
    "function one(lent a) {\n  return a.length;\n}\nown const xs = [[1], [2]];\nprint_line(`${one(lent xs[0], lent xs[1])}`);\n"
    "function two(lent a, lent b) {\n  return a.length + b.length;\n}\nown const xs = [[1], [2]];\nprint_line(`${two(lent xs[0], lent xs[1])}`);\n"
    "found 5:36 wrong: `lent xs[1]` goes to `one` where it takes no parameter (an extra argument, or a rest one): pass it to a `lent` parameter";
  pair "B: a loan after a spread argument"
    "function f(a, lent b) {\n  return b.length;\n}\nown const xs = [[1], [2]];\nconst rs = [0];\nprint_line(`${f(...rs, lent xs[0])}`);\n"
    "function f(lent b, a) {\n  return b.length;\n}\nown const xs = [[1], [2]];\nprint_line(`${f(lent xs[0], 0)}`);\n"
    "found 6:29 wrong: `lent xs[0]` comes after a spread argument, so the parameter it goes to isn't known: pass the loan before the spread, or the spread's items one by one";
  pair "R5a: a typed declaration names a loan"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nconst w: V = lent xs[0];\nprint_line(`${w.x}`);\n"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nprint_line(`${one(lent xs[0])}`);\n"
    "reader 9:14 not built yet: a loan can't be given a name yet: pass `lent xs[k]` straight to a function's `lent` parameter, and write a helper with `lent` parameters where it is read twice";
  pair "R5a: a later declarator names a loan"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nlet a: number = 0, w = lent xs[0];\nprint_line(`${a} ${w.x}`);\n"
    "type V = { x: number, tags: number[] };\nfunction h(lent a: V, n: i64): number {\n  return a.x;\n}\nfunction one(lent a: V): number {\n  return a.x;\n}\nown const xs: V[] = [{ x: 1, tags: [] }, { x: 2, tags: [] }];\nlet a: number = one(lent xs[0]);\nprint_line(`${a}`);\n"
    "reader 9:24 not built yet: a loan can't be given a name yet: pass `lent xs[k]` straight to a function's `lent` parameter, and write a helper with `lent` parameters where it is read twice";
  pair "a loan to new C(...) is refused"
    "class C {\n  constructor(a) {\n    print_line(`${a.length}`);\n  }\n}\nown const xs = [[1]];\nnew C(lent xs[0]);\n"
    "function one(lent a) {\n  return a.length;\n}\nown const xs = [[1]];\nprint_line(`${one(lent xs[0])}`);\n"
    "found 7:12 fact left out: `C`'s parameter `a` isn't `lent`, so it may keep `xs[0]`: declare it `lent a`";
  ()

let () =
  let read text = match Kava_program.read ~file:"pin.kava" text with Ok read -> read | Error (refusal : Refusal.t) -> failwith ("refused: " ^ refusal.why) in
  let rules_tree (read : Kava_program.read) = read.typed.ruled.owned.tree.tree in
  let kept (read : Kava_program.read) = List.filter (fun statement -> List.memq statement read.compilers_tree.statements) (rules_tree read).statements in
  let squares = "function sq(n: i32): i32 { return n * n; }\nexpect sq(3) === 9;\nprint_line(`${sq(4)}`);\n" in
  let with_expect = read squares in
  (match (rules_tree with_expect).statements with
   | [ declared; _; logged ] ->
     check "a top-level expect is dropped from C3, the other statements the rules' own nodes"
       (match with_expect.compilers_tree.statements with [ first; second ] -> first == declared && second == logged | _ -> false)
   | _ -> check "the rules' tree holds the expect as a statement" false);
  check "C3 still captures: a function is left" with_expect.compilers_tree.captures;
  let without = read "function sq(n: i32): i32 { return n * n; }\nprint_line(`${sq(4)}`);\n" in
  check "near miss: with no expect, C3 is the rules' tree itself" (without.compilers_tree == rules_tree without);
  check "near miss: a program's every statement is kept" (List.length (kept with_expect) = 2 && List.length (kept without) = 2);
  let lines_of traps = String.concat " " (List.map (fun (trap : Trap.t) -> string_of_int trap.position.line) traps) in
  let split = read "function sq(n: i32): i32 { return n * n; }\nexpect sq(3) + 1 === 10;\nprint_line(`${sq(4) + 1}`);\n" in
  same "a trap inside an expect lands in the expect traps" (lines_of split.expect_traps) "2";
  same "near miss: the same trap beside the expect, and the function's, are the program's" (lines_of split.program_traps) "1 3";
  same "the split keeps every trap, in typing's order" (lines_of (List.filter (fun trap -> List.memq trap split.program_traps || List.memq trap split.expect_traps) split.typed.proved.traps)) "1 2 3";
  same "near miss: a program with no expect has no expect traps" (lines_of without.expect_traps) "";
  let functions (statements : Ast.statement list) =
    let found = ref [] in
    Tree_nodes.iter
      (fun node -> match node with An_expression (Function definition) -> found := Printf.sprintf "%d@%d" definition.number definition.position.offset :: !found | _ -> ())
      statements;
    String.concat " " (List.sort compare !found)
  in
  let arrow = read "const xs = [1, 2];\nexpect xs.every((x) => x > 0) === true;\nprint_line(`${xs.map((y) => y)[0]}`);\n" in
  same "the rules' tree holds both arrows" (functions (rules_tree arrow).statements) "0@35 1@80";
  same "an arrow inside an expect is absent from C3; the one beside it keeps its place and number" (functions arrow.compilers_tree.statements) "1@80";
  check "C3 captures: the arrow beside the expect is left" arrow.compilers_tree.captures;
  let arrow_only = read "const xs = [1, 2];\nexpect xs.every((x) => x > 0) === true;\nprint_line(`${xs[0]}`);\n" in
  check "the rules' tree captures: the parser counted the expect's arrow" (rules_tree arrow_only).captures;
  check "near miss: C3 doesn't capture when the only function was the expect's" (not arrow_only.compilers_tree.captures);
  let slot_text (slot : Ast.slot) = match slot with Local _ -> "local" | Global _ -> "global" | Undeclared -> "undeclared" | Unresolved -> "unresolved" in
  let logged_slot (read : Kava_program.read) =
    match List.rev read.compilers_tree.statements with
    | Expression (Call { arguments = [ Single (Template (_, [ Unary { operand = Name ("x", slot, _); _ } ], _)) ]; _ }) :: _ -> slot_text slot
    | _ -> "no such statement"
  in
  let outcome text = match Kava_program.read ~file:"pin.kava" text with Ok read -> logged_slot read | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why in
  same "a name bound only inside an expect is no binding outside it"
    (outcome "const xs = [1, 2];\nexpect xs.every((x) => x > 0) === true;\nprint_line(`${typeof x}`);\n") "undeclared";
  same "near miss: the name declared beside the expect is a local"
    (outcome "const xs = [1, 2];\nconst x = 3;\nexpect xs.every((x) => x > 0) === true;\nprint_line(`${typeof x}`);\n") "local";
  let statement_count text = string_of_int (List.length (read text).compilers_tree.statements) in
  same "an expect is dropped from the compilers' tree" (statement_count "const x = 1;\nexpect x === 1;\nprint_line(`${typeof x}`);\n") "2";
  same "near miss: a lone literal outside an expect is kept" (statement_count "const x = 1;\ntrue;\nprint_line(`${typeof x}`);\n") "3";
  same "a statement starting right after an expect's `;` is kept"
    (match (read "const a = 1;\nexpect a === 1;print_line(`${a}`);\n").compilers_tree.statements with [ Declare _; Expression (Call _) ] -> "kept" | _ -> "lost")
    "kept";
  same "near miss: the expect before it is dropped, with a space or none"
    (statement_count "const a = 1;\nexpect a === 1; print_line(`${a}`);\n") "2"

let () =
  let visited text =
    match Front_end.resolved_program text Ast.Core with
    | Error _ -> "no parse"
    | Ok resolved ->
      let count = ref 0 in
      Tree_nodes.iter (fun node -> match node with An_expression (Function _) | A_statement (Function_declaration _) -> incr count | _ -> ()) resolved.tree.statements;
      Printf.sprintf "%d of %d" !count resolved.function_count
  in
  same "a function in a template's part" (visited "print_line(`a${(() => 1)()}b`);\n") "1 of 1";
  same "a function in a for loop's update" (visited "for (let i = 0; i < 2; i = (() => i + 1)()) {}\n") "1 of 1";
  same "a function in a parameter pattern's default" (visited "function f({ g = () => 1 }) { return g(); }\nprint_line(`${f({})}`);\n") "2 of 2";
  same "near miss: a function in a plain call's argument" (visited "print_line(`${(() => 1)()}`);\n") "1 of 1"

let () =
  let program n = "const a = 1;\n" ^ String.concat "" (List.init n (fun _ -> "expect a + 1 === 2;\n")) ^ "print_line(`${a}`);\n" in
  let read_once text = match Kava_program.read ~file:"t.kava" text with Ok read -> ignore (List.length read.expect_traps) | Error _ -> () in
  let words n =
    let text = program n in
    Gc.full_major ();
    let before = Gc.allocated_bytes () in
    read_once text;
    (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)
  in
  (match Kava_program.read ~file:"t.kava" (program 3) with
   | Ok read -> same "the growth program's expects are dropped" (string_of_int (List.length read.compilers_tree.statements)) "2"
   | Error refusal -> same "the growth program reads" refusal.why "");
  let word_ratio = words 32_000 /. Float.max (words 8_000) 1.0 in
  if word_ratio >= 6.0 then Printf.printf "read at 32000 expects against 8000: words ratio %.2f\n" word_ratio;
  check "read at 32,000 expects allocates under 6 times its words at 8,000 (linear 4, quadratic 16)" (word_ratio < 6.0)

let () =
  let unary_rows text =
    match Kava_program.typed ~file:"t.kava" text with
    | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why
    | Ok typed ->
      Typing_facts.Site_map.fold
        (fun (site : Typing_facts.site) _ rows ->
          match site.operation with Unary_operation -> rows ^ Printf.sprintf "%d:%d " site.position.line site.position.column | _ -> rows)
        typed.proved.typing.operation_shapes ""
  in
  same "a negated literal in Math.sqrt has its row" (unary_rows "const n: number = 2;\nprint_line(`${Math.sqrt(-1)} ${n}`);\n") "2:25 ";
  same "near miss: a negated literal with no context has none (LANGUAGE.md: literals alone agree on no type)"
    (unary_rows "const n: number = 2;\nprint_line(`${-1} ${n}`);\n") ""

let () =
  let program n = "const a: number = 1;\n" ^ String.concat "" (List.init n (fun _ -> "expect a + 1 === 2;\n")) ^ "print_line(`${a}`);\n" in
  let words n =
    let text = program n in
    Gc.full_major ();
    let before = Gc.allocated_bytes () in
    (match Kava_program.typed ~file:"t.kava" text with Ok _ -> () | Error _ -> ());
    (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)
  in
  same "the typed growth program types" (match Kava_program.typed ~file:"t.kava" (program 3) with Ok _ -> "typed" | Error refusal -> refusal.why) "typed";
  let word_ratio = words 32_000 /. Float.max (words 8_000) 1.0 in
  if word_ratio >= 6.0 then Printf.printf "typed at 32000 expects against 8000: words ratio %.2f\n" word_ratio;
  check "typed at 32,000 expects allocates under 6 times its words at 8,000 (linear 4, quadratic 16)" (word_ratio < 6.0)

let typed_outcome text =
  match Kava_program.typed ~file:"t.kava" text with
  | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
  | Ok _ -> "typed"

let () =
  let typed_call call = Printf.sprintf "function f(n: number, s: string): void {\n  %s;\n}\nf(1, \"red\");\n" call in
  let step_of outcome = match String.index_opt outcome ' ' with Some at -> String.sub outcome 0 at | None -> outcome in
  let is_arity outcome : bool =
    let words = " arity: `" in
    let n = String.length words in
    let rec found_at i = i + n <= String.length outcome && (String.sub outcome i n = words || found_at (i + 1)) in
    step_of outcome = "typing" && found_at 0
  in
  let calls =
    [ ("background", "background(s)", "background(s, n)", "background(n)");
      ("fill", "fill(s)", "fill()", "fill(n)");
      ("noFill", "noFill()", "noFill(s)", "");
      ("stroke", "stroke(s, n)", "stroke(s, n, n)", "stroke(s, s)");
      ("noStroke", "noStroke()", "noStroke(n)", "");
      ("line", "line(n, n, n, n)", "line(n, n, n)", "line(n, n, n, s)");
      ("rect", "rect(n, n, n, n)", "rect(n, n, n)", "rect(s, n, n, n)");
      ("circle", "circle(n, n, n)", "circle(n, n)", "circle(n, n, s)");
      ("ellipse", "ellipse(n, n, n, n)", "ellipse(n, n, n)", "ellipse(n, s, n, n)");
      ("text", "text(s, n, n, n)", "text(s, n)", "text(s, n, s)");
      ("forward", "forward(n)", "forward()", "forward(s)");
      ("back", "back(n)", "back(n, n)", "back(s)");
      ("turn", "turn(n)", "turn()", "turn(s)");
      ("penUp", "penUp()", "penUp(n)", "");
      ("penDown", "penDown()", "penDown(n)", "");
      ("goto", "goto(n, n)", "goto(n)", "goto(s, n)");
      ("mouseX", "const x: number = mouseX()", "mouseX(n)", "");
      ("mouseY", "const y: number = mouseY()", "mouseY(n)", "");
      ("keyIsDown", "const down: boolean = keyIsDown(s)", "keyIsDown()", "keyIsDown(n)") ]
  in
  List.iter
    (fun (name, right, miscounted, mistyped) ->
      same (Printf.sprintf "the canvas's `%s` called right is typed" name) (typed_outcome (typed_call right)) "typed";
      check (Printf.sprintf "near miss: `%s` of another count is refused by its arity" name) (is_arity (typed_outcome (typed_call miscounted)));
      if mistyped <> "" then
        same (Printf.sprintf "near miss: `%s` given the wrong kind is refused at typing" name) (step_of (typed_outcome (typed_call mistyped))) "typing")
    calls;
  same "`stroke` leaves its width out" (typed_outcome (typed_call "stroke(s)")) "typed";
  same "`text` leaves its size out" (typed_outcome (typed_call "text(s, n, n)")) "typed";
  same "`stroke` given three, its exact refusal" (typed_outcome (typed_call "stroke(s, n, n)"))
    "typing 2:9 arity: `stroke` takes 1 or 2 arguments, and is given 3: pass the color, and the width if it isn't 1, `stroke(c, w)`";
  same "a string where `line` takes a number, its exact refusal" (typed_outcome (typed_call "line(n, n, n, s)"))
    "typing 2:17 type: `s` is a built-in's number, which it converts to one, but it is a string: write `Number(s)` of it";
  same "`polygon` is refused in typed code, honestly" (typed_outcome (typed_call "polygon([[n, n], [n, n], [n, n]])"))
    "typing 2:10 type: `polygon` takes an array of [x, y] arrays, which the type rules don't type for the canvas host yet: draw the polygon from untyped code, or as lines";
  same "`onClick` is refused in typed code, honestly" (typed_outcome (typed_call "onClick(s)"))
    "typing 2:10 type: `onClick` takes a function the canvas host calls later, which typed code can't hand to the host: call `onClick` from untyped code";
  same "untyped `stroke` of three is accepted, as before the rows" (typed_outcome "stroke(\"red\", 1, 2);\n") "typed";
  same "near miss: `polygon` in untyped code is held as before" (typed_outcome "polygon([[1, 2], [3, 4], [5, 6]]);\n") "typed";
  same "near miss: `stroke` of one in untyped code is held" (typed_outcome "stroke(\"red\");\n") "typed";
  same "untyped `noFill(1)` is accepted, as the VM runs it" (typed_outcome "noFill(1);\n") "typed";
  same "untyped `background(\"red\", 1)` is accepted, as the VM runs it" (typed_outcome "background(\"red\", 1);\n") "typed";
  same "untyped `goto.speed = 1` is accepted: the host's name is no builtin global" (typed_outcome "goto.speed = 1;\n") "typed";
  same "near miss: typed `noFill(1)` is refused by its arity" (typed_outcome (typed_call "noFill(n)"))
    "typing 2:9 arity: `noFill` takes no arguments, and is given 1: call it with none";
  let natives = Roc.Rlist.to_list (Roc.Rlist.map Builtin_rules.canvas_natives Heap.native_name) in
  let untyped_natives = [ "polygon"; "onClick"; "onCollect" ] in
  same "every canvas native has a row, but the three typed code can't call"
    (String.concat " " (List.filter (fun name -> not (List.mem name untyped_natives)) natives))
    (String.concat " " Builtin_table.canvas_host_names);
  check "every row names a canvas native" (List.for_all (fun name -> List.mem name natives) Builtin_table.canvas_host_names);
  check "the three untyped natives are natives" (List.for_all (fun name -> List.mem name natives) untyped_natives)

let () =
  let text =
    String.concat "\n"
      [ "function f(xs: i32[], i: i32, m: Map<string, i32>, x: number): i32 {"; "  let n: i32 = 1;"; "  n += i;"; "  n++;"; "  xs[i] = Math.abs(n);";
        "  const a: i32 = (Math).abs(n);"; "  const b: i32 = n % i;"; "  const c: i32 = divTrunc(n, i);"; "  const d: i32 = n ** i;"; "  const e: i32 = -n;";
        "  const g: i32 = toI32(x);"; "  const h: i32 = xs[i];"; "  const k: i32 = m.get(\"a\");"; "  const s: i32 = n * i;"; "  const w: i32 = wrapI32(x);";
        "  return a + b;"; "}"; "print_line(`${f([1], 0, new Map(), 1.5)}`);"; "" ]
  in
  match Kava_program.read ~file:"t.kava" text with
  | Error refusal -> check ("the trap texts' program reads: " ^ refusal.why) false
  | Ok read ->
    let tokens = read.typed.ruled.owned.reader.tokens in
    let said (messages : Trap_texts.messages) =
      match messages with
      | Overflow_message text | Remainder_messages { zero = text } | Outside_message text | Missing_message text | Length_message text | Narrowed_message text -> text
      | Division_messages { overflow; zero } -> overflow ^ " / " ^ zero
      | Power_messages { overflow; negative } -> overflow ^ " / " ^ negative
      | Conversion_message { before; after } -> before ^ "<value>" ^ after
      | Silent -> "nothing"
    in
    same "each trap's message, in met order" (String.concat "\n" (List.map (fun trap -> said (Trap_texts.messages ~file:"t.kava" tokens trap)) read.program_traps))
      (String.concat "\n"
         [ "kava: i32 overflow: `+=` (t.kava, line 3, column 5)"; "kava: i32 overflow: `++` (t.kava, line 4, column 4)";
           "kava: i32 overflow: `Math.abs` (t.kava, line 5, column 11)"; "kava: item stored outside the array: `[]` (t.kava, line 5, column 5)";
           "kava: i32 overflow: `Math.abs` (t.kava, line 6, column 23)"; "kava: i32 remainder by zero: `%` (t.kava, line 7, column 20)";
           "kava: i32 overflow: `divTrunc` (t.kava, line 8, column 18) / kava: i32 division by zero: `divTrunc` (t.kava, line 8, column 18)";
           "kava: i32 overflow: `**` (t.kava, line 9, column 20) / kava: i32 power with a negative exponent: `**` (t.kava, line 9, column 20)";
           "kava: i32 overflow: `-` (t.kava, line 10, column 18)"; "kava: toI32 of <value> traps: no i32 holds it (t.kava, line 11, column 18)";
           "kava: item read outside the array: `[]` (t.kava, line 12, column 20)";
           "kava: get of a key the Map doesn't hold: `get` (t.kava, line 13, column 20)"; "kava: i32 overflow: `*` (t.kava, line 14, column 20)"; "nothing";
           "kava: i32 overflow: `+` (t.kava, line 16, column 12)" ])

let () =
  let program body = "let n: i64 = 0;\nfunction a(): void { n += 1; }\nfunction b(): void { n += 100; }\nlet t: boolean = n === 0;\n" ^ body in
  let refusal = "`a`'s result is `void`, so its call gives no value to use here: call it as a statement of its own, or give `a` its result's type" in
  same "a void call as a conditional's arm is refused" (typed_outcome (program "t ? a() : b();\n")) ("typing 5:5 type: " ^ refusal);
  same "near miss: the same as an if" (typed_outcome (program "if (t) a(); else b();\n")) "typed";
  same "a void call as a logical's operand is refused" (typed_outcome (program "t && a();\n")) ("typing 5:6 type: " ^ refusal);
  same "near miss: the same as an if" (typed_outcome (program "if (t) a();\n")) "typed";
  same "a void call printed is refused" (typed_outcome (program "print_line(`${a()}`);\n")) ("typing 5:15 type: " ^ refusal);
  same "near miss: the call, then a print" (typed_outcome (program "a();\nprint_line(`${n}`);\n")) "typed"

let () =
  let program body = "let n: i64 = 0;\nfunction a(): void { n += 1; }\nfunction u() { n += 1; }\nlet t: boolean = n === 0;\n" ^ body in
  let said = "`a`'s result is `void`, so its call gives no value to use here: call it as a statement of its own, or give `a` its result's type" in
  let unsaid =
    "`u` returns no value (no `return` in its body gives one), so its call gives no value to use here: call it as a statement of its own, or return a value from `u` and give it its result's type"
  in
  let refused name body at text = same name (typed_outcome (program body)) ("typing " ^ at ^ " type: " ^ text) in
  let typed name body = same name (typed_outcome (program body)) "typed" in
  refused "an unannotated void function's call printed is refused" "print_line(`${u()}`);\n" "5:15" unsaid;
  typed "near miss: the call, then a print" "u();\nprint_line(`${n}`);\n";
  typed "near miss: a function with no result type that returns a value" "function v() { return 1; }\nv();\n";
  refused "a function passing on a void call's value is void" "function w() { return u(); }\nprint_line(`${w()}`);\n" "6:15" "`w` returns no value (no `return` in its body gives one), so its call gives no value to use here: call it as a statement of its own, or return a value from `w` and give it its result's type";
  typed "near miss: it called as a statement" "function w() { return u(); }\nw();\n";
  refused "an if's test" "if (a()) n += 1;\n" "5:5" said;
  refused "an unannotated one's, too" "if (u()) n += 1;\n" "5:5" unsaid;
  typed "near miss: a boolean test" "if (t) a();\n";
  refused "a while's test" "while (a()) n += 1;\n" "5:8" said;
  refused "a not" "print_line(`${!a()}`);\n" "5:16" said;
  refused "a switch's discriminant" "switch (a()) { case 1: n += 1; }\n" "5:9" said;
  refused "a let's initializer" "let w = a();\n" "5:9" said;
  refused "an array's item" "const xs: i64[] = [a()];\n" "5:20" said;
  refused "a comparison's operand" "print_line(`${a() === undefined}`);\n" "5:15" said;
  refused "typeof's operand" "print_line(`${typeof a()}`);\n" "5:22" said;
  typed "near miss: a loop's update discards it" "for (let i: i64 = 0; i < 3; a()) { i += 1; }\n";
  typed "near miss: a callback that passes it on" "const xs: i64[] = [1, 2];\nxs.forEach((x) => a());\n"

let () =
  let program body = "let one: i64 = 1;\nfunction f(a: i64): i64 { return a; }\nfunction g(...xs: i64[]): i64 { return 0; }\nfunction h() { return 2; }\n" ^ body in
  let outcome body = typed_outcome (program body) in
  same "an extra argument is refused" (outcome "print_line(`${f(one, one)}`);\n")
    "typing 5:22 type: `f` takes 1 parameter, and this call passes 2 arguments: pass exactly one for each parameter (JavaScript would drop the rest)";
  same "near miss: exactly one" (outcome "print_line(`${f(one)}`);\n") "typed";
  same "one to a function of no parameters" (outcome "print_line(`${h(one)}`);\n")
    "typing 5:17 type: `h` takes 0 parameters, and this call passes 1 argument: pass exactly one for each parameter (JavaScript would drop the rest)";
  same "near miss: none to it" (outcome "h();\n") "typed";
  same "near miss: a rest parameter takes them all" (outcome "print_line(`${g(one, one, one)}`);\n") "typed"

let () =
  let unknown_rows text =
    match Kava_program.typed ~file:"t.kava" text with
    | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why
    | Ok typed ->
      let facts = typed.proved.typing in
      let at (p : Lexer.source_position) = Printf.sprintf "%d:%d" p.line p.column in
      let sites =
        Typing_facts.Site_map.fold
          (fun (site : Typing_facts.site) why rows -> rows ^ Printf.sprintf "site %s %s; " (at site.position) (Typing_texts.reason why))
          facts.unknown_sites ""
      in
      Typing_facts.Position_map.fold (fun p why rows -> rows ^ Printf.sprintf "binding %s %s; " (at p) (Typing_texts.reason why)) facts.unknown_bindings sites
  in
  same "an untyped function's values: each unknown site and local with its reason (the typed top level's call of it states none)"
    (unknown_rows "function show(a, b) {\n  const t = a + b;\n  print_line(`${t} ${-a}`);\n}\nconst z: i64 = 1;\nshow(z, 2);\n")
    "site 2:15 is a parameter with no type; site 3:22 has no known type; site 3:13 has no known type: it is a builtin's answer; binding 2:9 is a parameter with no type; ";
  same "near miss: typed code states no unknown, not even print_line's answer"
    (unknown_rows "const z: i64 = 1;\nconst y: i64 = z + 2;\nprint_line(`${y}`);\n") ""

let () =
  let outcome text = match Kava_program.typed ~file:"t.kava" text with Ok _ -> "accepted" | Error (refusal : Refusal.t) -> "refused: " ^ refusal.why in
  same "a local that starts as an integer literal takes its uses' type (Steve 12-20): an i32 total, an i64 after an i32, an index"
    (String.concat "|"
       [ outcome "function sumTo(n: i32): i32 {\n  let total = 0;\n  for (let i: i32 = 1; i <= n; i++) total += i;\n  return total;\n}\nprint_line(`${sumTo(3)}`);\n";
         outcome "function run(i: i32, j: i64): i64 {\n  let t = 0;\n  t += i;\n  t += j;\n  return t;\n}\nprint_line(`${run(1, 2)}`);\n";
         outcome "function scale(items: number[], k: number): number[] {\n  for (let i = 0; i < items.length; i++) items[i] = items[i] * k;\n  return items;\n}\nprint_line(`${scale([1, 2], 3).join(\",\")}`);\n";
         outcome "let i = 0;\ni++;\nconst n: i32 = i;\nprint_line(`${n}`);\n" ])
    "accepted|accepted|accepted|accepted";
  same "reads narrow and writes widen: two typed reads, an i32 and an i64, settle an i32; an i64 and a number too"
    (String.concat "|"
       [ outcome "let i = 0;\ni++;\nconst a: i32 = i;\nconst b: i64 = i;\nprint_line(`${a} ${b}`);\n";
         outcome "let i = 0;\ni++;\nconst a: i64 = i;\nconst b: number = i;\nprint_line(`${a} ${b}`);\n" ])
    "accepted|accepted";
  same "a write and a read that disagree name both"
    (outcome "function f(j: i64): number {\n  let t = 0;\n  t += j;\n  const x: number = t;\n  return x;\n}\nprint_line(`${f(2)}`);\n")
    "refused: type: `t` starts as an integer literal, so its uses give it its type, and `t += j` gives it an i64: no one type holds both an i64 and a number: write one to a typed local of its own";
  same "near miss: uses that disagree, an i64 and a number written, are refused"
    (outcome "function run(j: i64): number {\n  let t = 0;\n  t += j;\n  t += 0.5;\n  return t;\n}\nprint_line(`${run(2)}`);\n")
    "refused: type: `t` starts as an integer literal, so its uses give it its type, and `t += j` gives it an i64: no one type holds both an i64 and a number: write one to a typed local of its own"

let () =
  finish "MIDDLE"
