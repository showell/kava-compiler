let read path = In_channel.with_open_bin path In_channel.input_all

let programs folder = Corpus.programs folder ~marker:".proved"

type output =
  | Strip of string
  | Refusal of string
  | Broke of string

let refusal_line (refusal : Middle.Refusal.t) = Printf.sprintf "kava: %s (line %d, column %d)\n" refusal.why refusal.position.line refusal.position.column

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

let middle_refusal ~file text =
  try
    match Middle.Kava_program.typed ~file text with
    | Error refusal -> Ok (Some (refusal_line refusal))
    | Ok _ -> Ok None
  with e -> Error (Printexc.to_string e)

let later_edit_calls = Long_lists.append (Long_lists.map (fun name -> name ^ "(") Middle.Typing_shapes.reserved_names) [ ".take(" ]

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

let take_helper_start = "function $kava_take() {"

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
        let got = reader_strip ~file:(Filename.basename path) (Corpus.read_source path) in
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
          match middle_refusal ~file:(Filename.basename path) (Corpus.read_source path) with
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
