type t = { tree : Counted_tree.program; census : Trap_census.census }

type steps = { lifted : Kava_program.read; counts : String_counts.t; census : Trap_census.census; tree : Counted_tree.program }

let string_counts facts (read : Kava_program.read) : String_counts.t =
  let answers : Escapes.backend_answers =
    { record_kind = (fun _ -> None); boxed = (fun _ -> false); flat_literal = (fun _ -> false); fresh_string_method = (fun _ -> false) }
  in
  let escapes = Escapes.of_program read facts ~answers in
  let owned = Owned_frees.of_program read facts escapes in
  let is_constant_text (e : Ast.expression) : bool = match e with Text _ | Template (_, [], _) -> true | _ -> false in
  String_counts.of_program read facts ~escapes ~in_reset_pass:(fun _ -> false) ~scalar_replaced:(fun _ -> false) ~owned ~answers ~is_constant_text
    ~keeps_slots:false

let steps ~file (read : Kava_program.read) : (steps, Facts_refusal.refusal) result =
  let lifted = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] lifted in
  match string_counts facts lifted with
  | exception Facts_refusal.Refused r -> Error r
  | counts ->
      let checks = Proved_checks.of_program ~file ~calls:(Call_graph.of_program facts lifted.compilers_tree) facts lifted in
      Result.map (fun tree -> { lifted; counts; census = checks.census; tree }) (Counted_tree.of_program lifted facts counts checks.census)

let of_read ~file read = Result.map (fun (s : steps) : t -> { tree = s.tree; census = s.census }) (steps ~file read)
