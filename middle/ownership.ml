(* KavaScript's ownership rules: ownership.mli says what each entry is.
   Roc oracle: KavaOwnership. *)

type expects = Expects_as_code | Expects_cut

exception Crashed of string

(* The refusal of a program whose text without its additions the subset's
   parser refuses. *)
let subset_refusal = "the program without its additions is not in the JavaScript subset"

let blanked_text (reader : Reader_facts.t) expects =
  let expect_cuts =
    match expects with
    | Expects_as_code ->
      Long_lists.map
        (fun (expected : Reader_facts.expected) ->
          Edits.deletion reader.text
            { start = Tokens.start_offset reader.tokens expected.keyword; stop = Tokens.end_offset reader.tokens expected.keyword }
            Spaces_after)
        reader.expects
    | Expects_cut ->
      Long_lists.map (fun expected -> Edits.deletion reader.text (Reader_facts.expect_span reader expected) Spaces_after) reader.expects
  in
  Edits.blanked reader.text (Long_lists.append reader.strip_cuts (Long_lists.append (Reader_facts.tree_cut_spans reader) expect_cuts))

let parse_blanked reader expects =
  match Front_end.resolved_program (blanked_text reader expects) Ast.Core with
  | Ok resolved -> Ok resolved
  | Error (fault : Lexer.fault) -> Error { Refusal.rule = Parse; why = subset_refusal ^ ": " ^ fault.why; position = fault.position }

let found (reader : Reader_facts.t) (resolved : Resolve.resolved_program) =
  let facts = Ownership_facts.facts reader in
  let walk = Ownership_paths.started facts ~binding_count:resolved.binding_count in
  try
    let _out : Ownership_paths.out = Ownership_walk.block resolved.tree { path = Ownership_paths.empty_path; walk } in
    match List.find_opt (fun offset -> not (Ownership_paths.is_matched walk offset)) (Ownership_facts.parameter_offsets facts) with
    | Some offset ->
      let position =
        match Tokens.index_at_offset reader.tokens offset with
        | Some index -> (Tokens.get reader.tokens index).position
        | None -> invalid_arg "Ownership.found_in: a function's holds stand at a token"
      in
      Error
        { Refusal.rule = Ownership;
          why = Printf.sprintf "the parameters' holds at line %d match no function, a fault of kava's own" position.line;
          position }
    | None -> Ok (Ownership_paths.found walk)
  with
  | Ownership_names.Refused refusal -> Error refusal
  | Stack_overflow -> raise (Crashed "the ownership rules ran out of stack")
  | Out_of_memory -> raise (Crashed "the ownership rules ran out of memory")
