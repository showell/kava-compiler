(* Hand-written, not generated. The middle's strip compare (the U6-U9
   design's step U9-1): for every program under oracles/middle/programs,
   the middle's read (Middle.Kava_program.typed) and strip mode's text
   (Middle.Kava_output.strip), compared byte for byte with kava's own
   `strip` output, `<program>.strip.js`, or its refusal line,
   `<program>.strip.refusal`.

     compare_strips.exe <oracles/middle/programs>

   A middle that breaks (an exception, two of its edits overlapping)
   differs, whatever the oracle says. Every other program is in one kind:

   - a strip text matched: the middle reads the program and its strip text
     is the oracle's bytes;
   - a refusal matched: the oracle is a refusal its `.proved` oracle places
     at a step the middle has, and the middle's first refusal is the same
     line (Strip_refusals.verdict);
   - later layer: the oracle is a refusal of kava's cost step (U6) or of
     the contracts (U7), steps the middle doesn't have yet, never compared
     (strip_refusals.ml states the rule and why it is sound);
   - beyond the Roc: the oracle is a strip text, and the middle refuses it
     by a rule of kava's own the Roc lacks, as checks/beyond_roc.ml lists;
   - differs: anything else, each named with its first differing line.

   It prints one line of counts and the first differences, and exits 1
   when any program differs. *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec programs folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then programs path else if Filename.check_suffix name ".kava" then [ path ] else [])

(* What the middle made of a program. *)
type output =
  | Strip of string (* strip mode's text *)
  | Refusal of string (* its refusal line *)
  | Broke of string (* an exception: a failed invariant, overlapping edits *)

(* The middle's strip text or kava's refusal line (Oracle_texts.strip). *)
let middle_strip ~file text =
  try
    match Oracle_texts.strip ~file text with
    | Strip_refused line -> Refusal line
    | Strip_text js -> Strip js
  with e -> Broke (Printexc.to_string e)

(* Whether the middle's refusal line ("kava: <why> (line l, column c)") is
   one Beyond_roc lists for [path], by its text (the line names no step). *)
let is_beyond ~path line : bool =
  let why = if String.starts_with ~prefix:"kava: " line then String.sub line 6 (String.length line - 6) else line in
  Beyond_roc.is_beyond_text ~path ~why

let () =
  match Sys.argv with
  | [| _; folder |] | [| _; folder; "take" |] ->
    let take = Array.length Sys.argv = 3 in
    let outcomes = ref [] in
    let sorted path outcome = outcomes := (path, outcome) :: !outcomes in
    let all = programs folder in
    let texts = ref 0 and texts_matched = ref 0 and refusals = ref 0 and refusals_matched = ref 0 in
    let later_cost = ref 0 and later_contracts = ref 0 and beyond = ref 0 and differing = ref [] in
    let differs path detail = differing := (path, detail) :: !differing in
    let first_difference path oracle got =
      match Oracle_compare.first_difference oracle got with
      | Some (line, expected, actual) -> differs path (Printf.sprintf "line %d:\n    oracle: %s\n    port:   %s" line expected actual)
      | None -> differs path "(no line differs, yet the bytes do)"
    in
    List.iter
      (fun path ->
        let got = middle_strip ~file:(Filename.basename path) (read path) in
        let js = path ^ ".strip.js" and refusal = path ^ ".strip.refusal" in
        let oracle_is_refusal = Sys.file_exists refusal in
        incr (if oracle_is_refusal then refusals else texts);
        let oracle = if oracle_is_refusal then Beyond_roc.as_held ~path (read refusal) else if Sys.file_exists js then read js else "(no strip oracle)\n" in
        match got with
        | Broke why -> differs path ("the middle broke: " ^ why)
        | Strip got when not oracle_is_refusal -> if got = oracle then (sorted path "strip text"; incr texts_matched) else first_difference path oracle got
        | Refusal got when (not oracle_is_refusal) && is_beyond ~path got -> sorted path "refused beyond the Roc"; incr beyond
        | Refusal got when not oracle_is_refusal -> first_difference path oracle got
        | Strip _ | Refusal _ -> (
          let proved =
            match Strip_refusals.proved_outcome (Beyond_roc.as_held ~path (read (path ^ ".proved"))) with
            | Some proved -> proved
            | None ->
              Printf.printf "strip: %s.proved is no `kava-proved 1` oracle: neither a refusal nor a `judged` line after its header\n" path;
              exit 2
          in
          let middle = match got with Refusal line -> Some line | Strip _ | Broke _ -> None in
          match Strip_refusals.verdict ~strip:oracle ~proved ~middle with
          | Matched _ -> sorted path "refused alike"; incr refusals_matched
          | Later_cost -> sorted path "a later layer's: cost"; incr later_cost
          | Later_contracts -> sorted path "a later layer's: contracts"; incr later_contracts
          | Oracles_apart -> differs path (Printf.sprintf "the oracles part: the strip refusal is no cost step's, and .proved doesn't make it:\n    strip:   %s" oracle)
          | Differs -> first_difference path oracle (Option.value ~default:"(the middle reads the program)\n" middle)))
      all;
    (* Each program's outcome, held in oracles/middle/strip_outcomes.txt. *)
    let moved, written = Oracle_compare.outcomes_moved ~take ~held:(Filename.concat (Filename.dirname folder) "strip_outcomes.txt") !outcomes in
    List.iter (fun line -> differs line ("its outcome moved; this run's outcomes: " ^ written)) moved;
    let differing = List.rev !differing in
    Printf.printf "strip: %d of %d strip texts match; %d of %d refusals match; %d refusals a later layer, not compared (%d cost (U6), %d contracts (U7)); %d refused beyond the Roc (Beyond_roc); %d differ\n" !texts_matched !texts !refusals_matched !refusals
      (!later_cost + !later_contracts) !later_cost !later_contracts !beyond (List.length differing);
    List.iteri (fun i (path, detail) -> if i < 10 then Printf.printf "  %s, %s\n" path detail) differing;
    if differing <> [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/middle/programs> [take]\n" Sys.argv.(0);
    exit 2
