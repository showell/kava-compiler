(* Hand-written, not generated. The middle's end-to-end gate for its first
   written unit, U1+U2 (docs/MIDDLE.md): for every program under
   oracles/middle/programs, the hand-written reader (Middle.Kava_reader.read,
   middle/kava_reader.ml) and its strip edits applied as kava's
   strip mode applies them (KavaOutput.output_of: the edits inside each
   `expect` dropped, each `expect` deleted whole, Edits.text_with), compared
   byte for byte with kava's own `strip` output, `<program>.strip.js`, or
   its refusal line, `<program>.strip.refusal`.

     compare_reader_strips.exe <oracles/middle/programs>

   First, a reader that breaks (a Crash, an Invalid_argument, or two of its
   strip edits overlapping) differs, whatever the oracle says: a break is
   never put in a kind below. The reader is only the first of the middle's
   layers, so every other program falls in one of five kinds, every one
   counted:

   - match: the reader's strip text, or its refusal, is the oracle's bytes
     (or is, once the conversions the type rules prove are erased);
   - match, end to end: the reader reads the program, the oracle is a
     refusal its `.proved` oracle places at a step the middle has, and the
     middle's refusal, read by every step it has
     (Middle.Kava_program.typed, as compare_proved reads it), is the
     oracle's line. Any other line, or none, differs;
   - later layer: the reader reads the program and the oracle is a refusal
     of kava's cost step (U6) or of the contracts (U7), never compared.
     strip_refusals.ml states the rule and why it is sound; a refusal it
     places nowhere differs.
     Its limit is inherent: a reader that wrongly accepts what kava's
     reader refuses lands here too, since the driver can't tell from such
     a refusal which layer made it; only the later layers' own compares
     can tell the two apart;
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
let refusal_line (refusal : Middle.Refusal.t) = Printf.sprintf "kava: %s (line %d, column %d)\n" refusal.why refusal.position.line refusal.position.column

(* KavaOutput.output_of's `erased`: the strip cuts inside an `expect` (its
   bytes within the span; an empty cut at either edge belongs to the code
   beside it) dropped, and each `expect` statement deleted whole (KavaState's
   expect_statements). *)
let erased (facts : Middle.Reader_facts.t) =
  let spans = Long_lists.map (Middle.Reader_facts.expect_span facts) facts.expects in
  let is_inside (cut : Middle.Edits.span) : bool =
    List.exists
      (fun (span : Middle.Edits.span) ->
        let is_within : bool = cut.start >= span.start && cut.stop <= span.stop in
        let is_edge : bool = cut.stop = cut.start && (cut.start = span.start || cut.start = span.stop) in
        is_within && not is_edge)
      spans
  in
  let kept = List.filter (fun cut -> not (is_inside cut)) facts.strip_cuts in
  let expects = Long_lists.map (fun span -> Middle.Edits.deletion facts.text span Middle.Edits.Spaces_after) spans in
  Long_lists.map Middle.Edits.cut (Long_lists.append kept expects)

(* The reader's strip text of [text], its refusal line, or how it broke. *)
let reader_strip ~file text =
  try
    match Middle.Kava_reader.read ~file text with
    | Error refusal -> Refusal (refusal_line refusal)
    | Ok facts -> (
      match Middle.Edits.text_with text (erased facts) with
      | Ok stripped -> Strip stripped
      | Error (`Overlapping at) -> Broke (Printf.sprintf "two of the reader's edits overlap at byte %d" at))
  with
  | Invalid_argument why -> Broke ("invalid_arg: " ^ why)
  | Middle.Kava_reader.Crashed why -> Broke ("crash: " ^ why)

(* The middle's refusal line of [text], read by every step it has up to
   the type rules and the arity rule (Middle.Kava_program.typed, as
   compare_proved reads it), as a strip refusal prints it: None when it
   reads the program; or how its run broke. *)
let middle_refusal ~file text =
  try
    match Middle.Kava_program.typed ~file text with
    | Error refusal -> Ok (Some (refusal_line refusal))
    | Ok _ -> Ok None
  with e -> Error (Printexc.to_string e)

(* What only a later layer writes in strip mode (the header's list): a
   call of each of kava's own functions, from their one home, and `.take(`. *)
let later_edit_calls = Long_lists.append (Long_lists.map (fun name -> name ^ "(") Middle.Typing_shapes.reserved_names) [ ".take(" ]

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
  | [| _; folder |] | [| _; folder; "take" |] ->
    let take = Array.length Sys.argv = 3 in
    let all = programs folder in
    let matched_text = ref 0 and matched_refusal = ref 0 and conversions = ref 0 in
    let at_typing = ref 0 and at_arity = ref 0 and at_earlier_steps = ref 0 in
    let matched = ref 0 and later_cost = ref 0 and later_contracts = ref 0 and later_edits = ref 0 and differing = ref [] in
    let outcomes = ref [] in
    let sorted path outcome = outcomes := (path, outcome) :: !outcomes in
    let differs path line expected actual = differing := (path, Printf.sprintf "line %d:\n    oracle: %s\n    port:   %s" line expected actual) :: !differing in
    List.iter
      (fun path ->
        let got = reader_strip ~file:(Filename.basename path) (read path) in
        let js = path ^ ".strip.js" and refusal = path ^ ".strip.refusal" in
        let oracle_is_refusal = Sys.file_exists refusal in
        let oracle = if oracle_is_refusal then Beyond_roc.as_held ~path (read refusal) else if Sys.file_exists js then read js else "(no strip oracle)\n" in
        match got with
        | Broke why -> differing := (path, "the reader broke: " ^ why) :: !differing
        | Refusal got when got = oracle ->
          sorted path "the reader's refusal";
          incr matched;
          incr matched_refusal
        | Strip got when got = oracle ->
          sorted path "strip text";
          incr matched;
          incr matched_text
        | Strip _ when oracle_is_refusal -> (
          let proved =
            match Strip_refusals.proved_outcome (Beyond_roc.as_held ~path (read (path ^ ".proved"))) with
            | Some proved -> proved
            | None ->
              Printf.printf "reader strips: %s.proved is no `kava-proved 1` oracle: neither a refusal nor a `judged` line after its header\n" path;
              exit 2
          in
          match middle_refusal ~file:(Filename.basename path) (read path) with
          | Error why -> differing := (path, "the middle broke: " ^ why) :: !differing
          | Ok middle -> (
            match Strip_refusals.verdict ~strip:oracle ~proved ~middle with
            | Matched at ->
              sorted path (match at with Typing -> "refused at typing" | Arity -> "refused at arity" | Earlier_steps -> "refused at an earlier step");
              incr matched;
              incr (match at with Typing -> at_typing | Arity -> at_arity | Earlier_steps -> at_earlier_steps)
            | Later_cost -> sorted path "a later layer's: cost"; incr later_cost
            | Later_contracts -> sorted path "a later layer's: contracts"; incr later_contracts
            | Oracles_apart ->
              let said = match proved with Proved_reads -> "reads the program\n" | Proved_refuses { line; _ } -> line in
              differing := (path, Printf.sprintf "the oracles part: the strip refusal is no cost step's, and .proved doesn't make it:\n    strip:   %s    .proved: %s" oracle said) :: !differing
            | Differs -> (
              let got = Option.value ~default:"(the middle reads the program)\n" middle in
              match Oracle_compare.first_difference oracle got with
              | Some (line, expected, actual) -> differs path line expected actual
              | None -> differs path 1 oracle got)))
        | Strip got when conversions_erased got = oracle -> sorted path "strip text once the proved conversions are erased"; incr conversions
        | Strip got -> (
          match stray_difference ~got ~oracle with
          | None -> sorted path "strip text but for lines calling a later layer's edits"; incr later_edits
          | Some (line, expected, actual) -> differs path line expected actual)
        | Refusal got -> (
          match Oracle_compare.first_difference oracle got with
          | Some (line, expected, actual) -> differs path line expected actual
          | None -> ()))
      all;
    (* Each program's outcome, held in oracles/middle/reader_strip_outcomes.txt:
       a program that moves between kinds is named. *)
    let moved, written = Oracle_compare.outcomes_moved ~take ~held:(Filename.concat (Filename.dirname folder) "reader_strip_outcomes.txt") !outcomes in
    List.iter (fun line -> differing := (line, "its outcome moved; this run's outcomes: " ^ written) :: !differing) moved;
    let differing = List.rev !differing in
    Printf.printf
      "reader strips: %d of %d match (%d strip texts, %d the reader's refusals, %d refused at typing, %d at arity, %d at the earlier steps); %d match once the conversions the type rules prove are erased; %d refused by a later layer, not compared (%d at cost, %d at the contracts); %d differ only on lines calling another later layer's strip edits; %d differ\n"
      !matched (List.length all) !matched_text !matched_refusal
      !at_typing !at_arity !at_earlier_steps !conversions (!later_cost + !later_contracts) !later_cost !later_contracts !later_edits (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> [take]\n" Sys.argv.(0);
    exit 2
