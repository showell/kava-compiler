(* Hand-written, not generated. The middle's end-to-end gate for its first
   written unit, U1+U2 (docs/MIDDLE.md): for every program under
   oracles/middle/programs, the transpiled reader (Kava_reader.program, on
   front_end/kava_tokens.ml's tokens) and its strip edits applied as kava's
   strip mode applies them (KavaOutput.output_of: the edits inside each
   `expect` dropped, each `expect` deleted whole, Edits.text_with), compared
   byte for byte with kava's own `strip` output, `<program>.strip.js`, or
   its refusal line, `<program>.strip.refusal`.

     compare_reader_strips.exe <oracles/middle/programs>

   First, a reader that breaks (a Crash, an Invalid_argument, or two of its
   strip edits overlapping) differs, whatever the oracle says: a break is
   never put in a kind below. The reader is only the first of the middle's
   layers, so every other program falls in one of four kinds, every one
   counted:

   - match: the reader's strip text, or its refusal, is the oracle's bytes
     (or is, once the conversions the type rules prove are erased);
   - later layer: the reader reads the program and the oracle is a refusal,
     which a layer after the reader makes (ownership, the rules, typing,
     cost: U3 to U6), never compared. Its limit is inherent: a reader that
     wrongly accepts what kava's reader refuses lands here too, since the
     driver can't tell from the oracle's refusal which layer made it; only the later layers' own compares,
     as they are written, can tell the two apart;
   - later edits: the reader's strip text differs from the oracle's only on
     lines where it calls what only a later layer writes in strip mode: one
     of kava's own functions (KavaTypingShapes.reserved: the conversions and
     divisions the type rules prove, KavaTypingEdits.strip_edits, and the
     search, KavaTypingEdits.search_edits) or a `.take(`, which the
     ownership rules place (KavaOutput.taken_edits), plus the `$kava_take`
     helper strip mode appends after a program it places a take in. The
     two texts have the same lines, so every other line is compared; a line
     holding a call is not, and is held as those layers are written;
   - differs: anything else, each named with its first differing line.

   It prints the counts and the first differences, and exits 1 when any
   program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* What the reader made of a program. *)
type output =
  | Strip of string (* its strip text *)
  | Refusal of string (* its refusal line *)
  | Broke of string (* a crash, a failed invariant or overlapping edits *)

(* kava's refusal line (Kava.roc). *)
let refusal_line (fault : Lexer.fault) = Printf.sprintf "kava: %s (line %d, column %d)\n" fault.why fault.position.line fault.position.column

(* KavaOutput.output_of's `erased`: the edits inside an `expect` (its bytes
   within the span; an insertion at either edge belongs to the code beside
   it) dropped, and each `expect` statement deleted whole. *)
let erased (reader : Kava_state.state) (edits : Edits.edit Roc.Rlist.t) =
  let is_inside (edit : Edits.edit) : bool =
    Roc.Rlist.any reader.expects (fun (expected : Kava_state.expected) ->
        let span = expected.span in
        let is_within : bool = edit.start >= span.start && edit.end_ <= span.end_ in
        let is_edge : bool = edit.end_ = edit.start && (edit.start = span.start || edit.start = span.end_) in
        is_within && not is_edge)
  in
  Roc.Rlist.concat (Roc.Rlist.drop_if edits is_inside) (Kava_state.expect_statements reader)

(* The reader's strip text of [text], its refusal line, or how it broke. *)
let reader_strip ~file text =
  try
    match Kava_tokens.spanned_tokens text with
    | Error fault -> Refusal (refusal_line fault)
    | Ok tokens -> (
      let src = Roc.Rlist.of_list (List.init (String.length text) (fun i -> Char.code text.[i])) in
      match Kava_reader.program { src; tokens; file; contracts = Proved } with
      | Error fault -> Refusal (refusal_line fault)
      | Ok reader -> (
        match Edits.text_with src (erased reader reader.strip_edits) with
        | Ok stripped -> Strip stripped
        | Error (Overlapping at) -> Broke (Printf.sprintf "two of the reader's edits overlap at byte %d" at)))
  with
  | Roc.Crash.Crash why -> Broke ("crash: " ^ why)
  | Invalid_argument why -> Broke ("invalid_arg: " ^ why)

(* What only a later layer writes in strip mode (the header's list). *)
let later_edit_calls =
  [ "toI32("; "toI64("; "toNumber("; "divTrunc("; "divFloor("; "wrapI32("; "wrapI64("; "indexOfFrom("; ".take(" ]

(* [text] with each conversion's name erased where it is called: what
   strip mode writes for a conversion the type rules prove
   (KavaTypingEdits.strip_edits' Converted and Kept: the name, its
   parentheses kept). *)
let conversions_erased text =
  let names = [ "toI32("; "toI64("; "toNumber(" ] in
  let out = Buffer.create (String.length text) in
  let rec from i =
    if i >= String.length text then ()
    else
      match List.find_opt (fun n -> i + String.length n <= String.length text && String.sub text i (String.length n) = n) names with
      | Some n when i = 0 || not (match text.[i - 1] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' | '.' -> true | _ -> false) ->
        Buffer.add_char out '(';
        from (i + String.length n)
      | _ ->
        Buffer.add_char out text.[i];
        from (i + 1)
  in
  from 0;
  Buffer.contents out

let contains_text text part =
  let n = String.length part in
  let rec from i = i + n <= String.length text && (String.sub text i n = part || from (i + 1)) in
  from 0

(* The `$kava_take` helper's first line: strip mode appends the helper,
   from this line to the end, after a program it places a take in
   (KavaOutput's take helper). *)
let take_helper_start = "function $kava_take() {"

(* The later-edits kind's rule: [oracle], less a `$kava_take` helper at its
   end (allowed only when [got] calls `.take(`), has [got]'s lines, and each
   line where the two differ calls one of [later_edit_calls] in [got]. The
   first line that breaks the rule, else None. *)
let stray_difference ~got ~oracle =
  let got_lines = String.split_on_char '\n' got in
  let calls_take = List.exists (fun line -> contains_text line ".take(") got_lines in
  let rec program_part = function
    | [] -> []
    | line :: _ when calls_take && line = take_helper_start -> [ "" ]
    | line :: rest -> line :: program_part rest
  in
  let rec walk n expected got =
    match (expected, got) with
    | [], [] -> None
    | x :: expected, y :: got when x = y || List.exists (contains_text y) later_edit_calls -> walk (n + 1) expected got
    | x :: _, y :: _ -> Some (n, x, y)
    | x :: _, [] -> Some (n, x, "(the port's output ends)")
    | [], y :: _ -> Some (n, "(the oracle ends)", y)
  in
  walk 1 (program_part (String.split_on_char '\n' oracle)) got_lines

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = programs folder in
    let matched_text = ref 0 and matched_refusal = ref 0 and conversions = ref 0 in
    let matched = ref 0 and later_layer = ref 0 and later_edits = ref 0 and differing = ref [] in
    let differs path line expected actual = differing := (path, Printf.sprintf "line %d:\n    oracle: %s\n    port:   %s" line expected actual) :: !differing in
    List.iter
      (fun path ->
        let got = reader_strip ~file:(Filename.basename path) (read path) in
        let js = path ^ ".strip.js" and refusal = path ^ ".strip.refusal" in
        let oracle_is_refusal = Sys.file_exists refusal in
        let oracle = if oracle_is_refusal then read refusal else if Sys.file_exists js then read js else "(no strip oracle)\n" in
        match got with
        | Broke why -> differing := (path, "the reader broke: " ^ why) :: !differing
        | Refusal got when got = oracle ->
          incr matched;
          incr matched_refusal
        | Strip got when got = oracle ->
          incr matched;
          incr matched_text
        | Strip _ when oracle_is_refusal -> incr later_layer
        | Strip got when conversions_erased got = oracle -> incr conversions
        | Strip got -> (
          match stray_difference ~got ~oracle with
          | None -> incr later_edits
          | Some (line, expected, actual) -> differs path line expected actual)
        | Refusal got -> (
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) -> differs path line expected actual
          | None -> ()))
      all;
    let differing = List.rev !differing in
    Printf.printf
      "reader strips: %d of %d match (%d strip texts, %d refusals); %d match once the conversions the type rules prove are erased; %d refused by a later layer, not compared; %d differ only on lines calling another later layer's strip edits; %d differ\n"
      !matched (List.length all) !matched_text !matched_refusal !conversions !later_layer !later_edits (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs>\n" Sys.argv.(0);
    exit 2
