(* The steps a program is read by, in KavaProgram.read_steps' order, through
   the compilers' tree; the cost check (U6) and the contracts (U7) are
   later layers. *)

type owned = {
  reader : Reader_facts.t;
  tree : Resolve.resolved_program;
  bindings : Bindings_facts.t;
  kinds : Receiver_kinds.t;
  searches : Lexer.source_position list;
  found : Ownership_facts.found;
}

let owned ~file text =
  let ( let* ) = Result.bind in
  let* reader = Kava_reader.read ~file text in
  let* () = Rules_on_reader.claims_measured reader in
  let* () = Rules_on_reader.ghosts_kept_apart reader in
  let* tree = Ownership.parse_blanked reader Expects_as_code in
  let* () = Expects_read_only.expects_read_only reader tree.tree in
  (* The rules that resolve a name read the bindings, gathered once from
     the tree; the defaults rule reads them before the ownership rules run. *)
  let bindings = Bindings_walk.facts tree in
  let kinds = Receiver_kinds.table bindings in
  let searches = Rules_on_bindings.search_calls bindings in
  let* () = Rules_on_bindings.defaults_held bindings in
  let* () = Rules_on_bindings.math_held bindings in
  let* () = Rules_on_bindings.searches_held bindings searches in
  let* () = Rules_on_bindings.builtins_kept bindings kinds in
  let* found = Ownership.found reader tree in
  Ok { reader; tree; bindings; kinds; searches; found }

type ruled = { owned : owned; is_judged : bool }

let ruled ~file text =
  let ( let* ) = Result.bind in
  let* owned = owned ~file text in
  let { reader; bindings; _ } = owned in
  let* () = Rules_on_both.handovers_held reader bindings in
  let* () = Rules_on_bindings.block_functions_held bindings in
  let* () = Early_calls.early_calls_held owned.tree in
  (* The static cost check (U6) would be here, in a build whose claims are
     checked; the `kava-proved 1` oracle leaves them to be measured. *)
  let* () = Rules_on_reader.enforced_only reader Enforced_only in
  Ok { owned; is_judged = Judged.is_judged reader }

let arity_reported (ruled : ruled) = if ruled.is_judged then Ok () else Rules_on_bindings.arity_held ruled.owned.bindings ruled.owned.kinds

type typed = { ruled : ruled; proved : Typing.proved }

let typed ~file text =
  let ( let* ) = Result.bind in
  let* ruled = ruled ~file text in
  let { reader; tree; bindings; _ } = ruled.owned in
  let* proved = Typing.proved_program reader tree ~written_methods:bindings.written_methods in
  (* The contracts (U7) would be here. *)
  let* () = arity_reported ruled in
  Ok { ruled; proved }

type read = { typed : typed; compilers_tree : Ast.program; program_traps : Trap.t list; expect_traps : Trap.t list }

exception Found

(* A node's own place, for the nodes that carry one. *)
let expression_place (code : Ast.expression) : Lexer.source_position option =
  match code with
  | Name (_, _, at) | Array_lit (_, at) | Destructure (_, _, at) | New (_, _, at) | Instance_of (_, _, _, at) -> Some at
  | Unary { position; _ } | Binary { position; _ } | Assign { position; _ } | Update { position; _ } | Member { position; _ } | Index { position; _ }
  | Call { position; _ } | Optional_member { position; _ } | Optional_index { position; _ } | Optional_call { position; _ } ->
    Some position
  | Function { position; _ } -> Some position
  | Number _ | Text _ | Template _ | Boolean _ | Null | Undefined | Object_lit _ | Logical _ | Conditional _ | Chain _ | Instance _ -> None

let is_inside (span : Edits.span) (at : Lexer.source_position) : bool = span.start <= at.offset && at.offset < span.stop

(* Whether a node of [statements] passes [test]. *)
let has_node test statements : bool =
  try
    Tree_nodes.iter (fun node -> if test node then raise Found) statements;
    false
  with Found -> true

(* Whether a top-level statement is an expression statement with a placed
   node inside one of [spans]. *)
let is_inside_spans spans (statement : Ast.statement) : bool =
  match statement with
  | Expression _ ->
    has_node
      (fun node ->
        match node with
        | Tree_nodes.An_expression code -> (
          match expression_place code with Some at -> List.exists (fun span -> is_inside span at) spans | None -> false)
        | A_statement _ | A_pattern _ -> false)
      [ statement ]
  | _ -> false

(* An expect is found in the tree by a placed node inside it, and a lone
   literal (`expect true;`) has none. The type rules refuse one in a judged
   program (Typing_texts.unmet_expect_refusal); this refuses it in any
   other, at the expects' step, with the same words: the first expect none
   of [dropped] is inside. *)
let lone_literal_refusal (reader : Reader_facts.t) dropped =
  List.find_map
    (fun (expected : Reader_facts.expected) ->
      if List.exists (is_inside_spans [ Reader_facts.expect_span reader expected ]) dropped then None
      else Some { Refusal.rule = Expects; why = "an `expect` states a comparison or a call, not a lone literal"; position = (Tokens.get reader.tokens expected.keyword).position })
    reader.expects

let is_function_node (node : Tree_nodes.node) : bool = match node with An_expression (Function _) | A_statement (Function_declaration _) -> true | _ -> false

(* The compilers' tree (C3, docs/MIDDLE_TYPES.md): the typed tree with its
   top-level `expect` statements dropped, so every node, binding and
   function number is the typed tree's; the program block captures only if
   a function is left in it (the parser counted those inside an expect). An
   expect is an expression, so it declares no name the rest can read. *)
let compilers_tree (reader : Reader_facts.t) (tree : Ast.program) =
  if reader.expects = [] then Ok tree
  else
    let expect_spans = Long_lists.map (Reader_facts.expect_span reader) reader.expects in
    let dropped, statements = List.partition (is_inside_spans expect_spans) tree.statements in
    if List.length dropped = List.length reader.expects then Ok { tree with statements; captures = tree.captures && has_node is_function_node statements }
    else
      match lone_literal_refusal reader dropped with
      | Some refusal -> Error refusal
      | None ->
        invalid_arg
          (Printf.sprintf "Kava_program.compilers_tree: %d expects, but %d top-level statements are theirs, a fault of kava's own" (List.length reader.expects)
             (List.length dropped))

let is_inside_expect (reader : Reader_facts.t) (trap : Trap.t) : bool = List.exists (fun expected -> is_inside (Reader_facts.expect_span reader expected) trap.position) reader.expects

let read ~file text =
  let ( let* ) = Result.bind in
  (* The static cost check (U6) and the contracts (U7) are later layers:
     [typed] runs neither, and says where each goes. *)
  let* typed = typed ~file text in
  let { reader; tree; _ } = typed.ruled.owned in
  let* compilers_tree = compilers_tree reader tree.tree in
  let expect_traps, program_traps = List.partition (is_inside_expect reader) typed.proved.traps in
  Ok { typed; compilers_tree; program_traps; expect_traps }
