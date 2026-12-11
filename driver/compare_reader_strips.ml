(* Hand-written, not generated. The middle's end-to-end gate for its first
   written unit, U1+U2 (docs/MIDDLE.md): for every program under
   oracles/middle/programs, the transpiled reader (Kava_reader.program, on
   compiler/kava_tokens.ml's tokens) and its strip edits applied as kava's
   strip mode applies them (KavaOutput.output_of: the edits inside each
   `expect` dropped, each `expect` deleted whole, Edits.text_with), compared
   byte for byte with kava's own `strip` output, `<program>.strip.js`, or
   its refusal line, `<program>.strip.refusal`.

     compare_reader_strips.exe <oracles/middle/programs>

   The reader is only the first of the middle's layers, so each program
   falls in one of four kinds, every one counted:

   - match: the reader's strip text, or its refusal, is the oracle's bytes;
   - later layer: the reader reads the program and the oracle is a refusal,
     which a layer after the reader makes (ownership, the rules, typing,
     cost: U3 to U6), never compared;
   - later edits: the reader's strip text differs from the oracle's, and the
     program calls what only a later layer writes in strip mode: one of
     kava's own functions (KavaTypingShapes.reserved: the conversions and
     divisions the type rules prove, KavaTypingEdits.strip_edits, and the
     search, KavaTypingEdits.search_edits) or a `.take(`, which the
     ownership rules place (KavaOutput.taken_edits); never compared. This
     kind is read from the program's text, so it is a bound on what the
     reader alone can be held to, not a proof the difference is the later
     layer's: it goes as those layers are written;
   - differs: anything else, each named with its first differing line.

   It prints the counts and the first differences, and exits 1 when any
   program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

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

(* The reader's strip text of [text], or its refusal line. *)
let reader_strip ~file text =
  match Kava_tokens.spanned_tokens text with
  | Error fault -> refusal_line fault
  | Ok tokens -> (
    let src = Roc.Rlist.of_list (List.init (String.length text) (fun i -> Char.code text.[i])) in
    match Kava_reader.program { src; tokens; file; contracts = Proved } with
    | Error fault -> refusal_line fault
    | Ok reader -> (
      match Edits.text_with src (erased reader reader.strip_edits) with
      | Ok stripped -> stripped
      | Error (Overlapping at) -> Printf.sprintf "two of the reader's edits overlap at byte %d\n" at))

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

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let all = programs folder in
    let matched_text = ref 0 and matched_refusal = ref 0 and conversions = ref 0 in
    let matched = ref 0 and later_layer = ref 0 and later_edits = ref 0 and differing = ref [] in
    List.iter
      (fun path ->
        let text = read path in
        let got =
          try reader_strip ~file:(Filename.basename path) text with
          | Roc.Crash.Crash why -> "crash: " ^ why ^ "\n"
          | Invalid_argument why -> "invalid_arg: " ^ why ^ "\n"
        in
        let js = path ^ ".strip.js" and refusal = path ^ ".strip.refusal" in
        let oracle_is_refusal = Sys.file_exists refusal in
        let oracle = if oracle_is_refusal then read refusal else if Sys.file_exists js then read js else "(no strip oracle)\n" in
        let got_refusal = String.length got >= 6 && String.sub got 0 6 = "kava: " in
        if got = oracle then begin
          incr matched;
          if got_refusal then incr matched_refusal else incr matched_text
        end
        else if oracle_is_refusal && not got_refusal then incr later_layer
        else if (not oracle_is_refusal) && (not got_refusal) && conversions_erased got = oracle then incr conversions
        else if (not oracle_is_refusal) && (not got_refusal) && List.exists (contains_text text) later_edit_calls then incr later_edits
        else
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) -> differing := (path, line, expected, actual) :: !differing
          | None -> ())
      all;
    let differing = List.rev !differing in
    Printf.printf
      "reader strips: %d of %d match (%d strip texts, %d refusals); %d match once the conversions the type rules prove are erased; %d refused by a later layer, %d with another later layer's strip edits, not compared; %d differ\n"
      !matched (List.length all) !matched_text !matched_refusal !conversions !later_layer !later_edits (List.length differing);
    List.iteri
      (fun i (path, line, expected, actual) ->
        if i < 10 then Printf.printf "  %s, line %d:\n    oracle: %s\n    port:   %s\n" path line expected actual)
      differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs>\n" Sys.argv.(0);
    exit 2
