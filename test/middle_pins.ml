open Middle

let place (p : Lexer.source_position) = Printf.sprintf "%d:%d" p.line p.column

let ownership_outcome text =
  match Kava_reader.read ~file:"t.kava" text with
  | Error refusal -> "reader: " ^ refusal.why
  | Ok reader -> (
    let refused (refusal : Refusal.t) = Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why in
    match Ownership.parse_blanked reader Expects_as_code with
    | Error refusal -> refused refusal
    | Ok tree -> (
      match Expects_read_only.expects_read_only reader tree.tree with
      | Error refusal -> refused refusal
      | Ok () -> (
        match Ownership.found reader tree ~uses:(Global_uses.of_program tree.tree) with
        | Error refusal -> refused refusal
        | Ok found ->
          let places items = String.concat "," (List.map place items) in
          Printf.sprintf "moves [%s] appends [%s] takes [%s]" (places found.moves)
            (String.concat "," (List.map (fun (a : Ownership_facts.append) -> place a.name ^ "+" ^ place a.operator) found.appends))
            (String.concat "," (List.map (fun (t : Ownership_facts.take) -> place t.dot ^ "/" ^ place t.call) found.takes)))))

let found_of_outcome text =
  match Kava_program.owned ~file:"t.kava" text with
  | Ok _ -> "found"
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
