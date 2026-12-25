open Middle

let place (p : Source_position.t) = Printf.sprintf "%d:%d" p.line p.column

let ownership_outcome text =
  match Kava_reader.read ~file:"t.kava" text with
  | Error refusal -> "reader: " ^ refusal.why
  | Ok reader -> (
    let refused (refusal : Refusal.t) = Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why in
    let read_only =
      Result.bind (Ownership.parsed_blanked reader) (fun parsed ->
          Result.bind (Expects_read_only.writes_refused reader parsed.tree) (fun () ->
              Result.bind (One_effect.kava_tree parsed) (fun tree -> Result.map (fun () -> tree) (Expects_read_only.expects_read_only reader tree.tree))))
    in
    match read_only with
    | Error refusal -> refused refusal
    | Ok tree -> (
        match Ownership.found reader (Tree_types.of_program reader tree) tree ~uses:(Global_uses.of_program (Ast.as_block tree.tree)) with
        | Error refusal -> refused refusal
        | Ok found ->
          let places items = String.concat "," (List.map place items) in
          Printf.sprintf "moves [%s] appends [%s] takes [%s]" (places found.moves)
            (String.concat "," (List.map (fun (a : Ownership_facts.append) -> place a.name ^ "+" ^ place a.operator) found.appends))
            (String.concat "," (List.map (fun (t : Ownership_facts.take) -> place t.dot ^ "/" ^ place t.call) found.takes))))

let found_of_outcome text =
  match Kava_program.owned ~file:"t.kava" text with
  | Ok _ -> "found"
  | Error refusal -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why
