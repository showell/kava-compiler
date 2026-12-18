let read path = In_channel.with_open_bin path In_channel.input_all

let programs folder = Corpus.programs folder ~marker:".proved"

type output =
  | Strip of string
  | Refusal of string
  | Broke of string

let middle_strip ~file text =
  try
    match Oracle_texts.strip ~file text with
    | Strip_refused line -> Refusal line
    | Strip_text js -> Strip js
  with e -> Broke (Printexc.to_string e)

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
        let got = middle_strip ~file:(Filename.basename path) (Corpus.read_source path) in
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
