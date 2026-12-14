(* The names check's fixtures (docs/PLAN.md, "Checking the emitted OCaml"):
   each name capture a review found, as a Roc tree built by hand the way
   the reader would give it. The transpiler refuses no capture, so the
   emitter writes the capturing OCaml and transpiler/checks/check_names.exe must catch
   it; and beside each, its near miss, which must check clean.

     name_fixtures.exe <out folder>

   writes each fixture as `<name>.ml` and `<name>.names`, and
   `expected.txt`: one `<name> caught` or `<name> clean` a line.
   scripts/transpiled_trees.shale builds them and holds the checker to it. *)

open Syntax

let next_id = ref 0

let node shape =
  incr next_id;
  { id = !next_id; roc_kind = "fixture"; span = None; shape }

let variable name = node (Variable { qualifier = None; base = name })
let own_read name = node (Variable { qualifier = Some "M"; base = name })
let call f arguments = node (Call { callee = variable f; arguments })
let set v e = node (Assign { variable = v; assigned = e })
let var v e = node (Var { variable = v; initial = e })
let value e = node (Expression_statement e)
let bind n e = node (Let { pattern = node (Binding n); bound = e })
let block statements = node (Block statements)
let text s = node (String_literal [ Text s ])

(* A var assigned inside an `if`, which makes it a ref. *)
let set_in_if statements =
  value (node (If { condition = variable "c"; then_branch = block (statements @ [ value (variable "x") ]); else_branch = Some (variable "x") }))

let type_name n = node (Type_name n)
let type_variable n = node (Type_variable n)
let function_type parameters result = node (Type_function { parameters; result })

let ok_err_match ~scrutinee ~ok_binder ~ok_body ~err_body =
  node
    (Match
       { scrutinee;
         branches =
           [ { pattern = node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding ok_binder) ] }); guard = None; body = ok_body };
             { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Binding "e") ] }); guard = None; body = err_body } ] })

let definition name annotation parameters body =
  { definition_span = None; definition_name = name; annotation = Some annotation;
    definition_value = node (Lambda { parameters = List.map (fun p -> node (Binding p)) parameters; body }) }

let value_definition name v = { definition_span = None; definition_name = name; annotation = None; definition_value = v }

(* The module's own functions the bodies call, generic so any body types. *)
let stubs =
  let a = type_variable "a" and b = type_variable "b" in
  [ definition "g" (function_type [ a ] a) [ "v" ] (variable "v");
    definition "h" (function_type [ a ] a) [ "v" ] (variable "v");
    definition "h2" (function_type [ a; b ] a) [ "v"; "w" ] (variable "v");
    definition "apply" (function_type [ function_type [ a ] b; a ] b) [ "fn"; "v" ] (call "fn" [ variable "v" ]) ]

(* Each fixture numbers its own nodes from here, so adding a fixture
   renumbers no other's. *)
let ids_after_stubs = !next_id

(* f's parameters: x, c, xs, r and k, each a name the bodies read. *)
let f body =
  definition "f"
    (function_type
       [ type_name "U8"; type_name "Bool"; node (Type_apply { constructor = "List"; arguments = [ type_name "U8" ] });
         node (Type_apply { constructor = "Try"; arguments = [ type_name "U8"; type_name "U8" ] }); type_name "Bool" ]
       (type_name "U8"))
    [ "x"; "c"; "xs"; "r"; "k" ] body

let weights =
  [ ("keyword-rename", 1); ("long-function", 4); ("deep-nesting", 3); ("return-exception", 1); ("default-on-missing", 3);
    ("checked-u64-sub", 2); ("append-in-loop", 2); ("fragment", 8); ("unit-as-data", 2); ("bare-preposition-name", 1);
    ("record-as-named-arguments", 2); ("unread-field", 2); ("dec-as-int", 2); ("duplicate-shape", 2); ("string-builder-declined", 3) ]

(* A node typed on its own line: [types] gives the line's checked type. *)
let typed_node line shape =
  incr next_id;
  { id = !next_id; roc_kind = "fixture"; span = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } }; shape }

let environment ~types ~declared renames =
  let table = Hashtbl.create 4 in
  List.iter (fun (k, v) -> Hashtbl.replace table k v) renames;
  let records =
    List.map
      (fun (line, type_text) ->
        { Checked_types.category = Checked_types.Expression; tag = "fixture";
          span = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } }; type_text })
      types
  in
  {
    Translate.refusals = Refusal.collector ();
    types = Checked_types.index records;
    names = (Names.of_renames (table));
    module_name = "M";
    record_aliases = [];
    weights;
    loop_depth = 0;
    recursion_groups = [];
    imported_aliases = [];
    pairs = [];
    alias_parameters = [];
    is_printer = false;
    declared_unions = [];
    calls_to = [];
    uses_let_star = false;
    cut_over = [];
    cut_over_shapes = Cut_over_shapes.empty;
    equality_declared = declared;
    equality_wanted = [];
    structural_types = [];
    builders = String_builders.empty;
    totality = Totality.empty;
    named_arguments = Named_arguments.empty;
    parameter_annotations = [];
    result_annotations = [];
    options = Options.empty;
    faults = Faults.empty;
    counts = Counts.empty;
    current_definition = Translate.fresh_definition_state ();
    roc_can_scopes = None;

  }

(* [mutation]: a text the emitted OCaml must hold once, and the text of the
   same length it is replaced with: an emitter bug planted in the output (a
   dropped binder), which the checker must catch. [type_declarations] are
   the module's own types, [types] the checked types by line, and
   [compared] the declared types whose derived equality the module holds. *)
type fixture = {
  name : string;
  caught : bool;
  renames : (string * string) list;
  definitions : definition list;
  mutation : (string * string) option;
  type_declarations : type_declaration list;
  types : (int * string) list;
  compared : string list;
}

let untyped = ([], [], [])

(* A repro and its near miss: [make binder] with the capturing binder, then
   with a harmless one. *)
let pair ?(renames = fun _ -> []) ?(extra = fun _ -> []) name ~capturing ~harmless make =
  let one caught choice =
    next_id := ids_after_stubs;
    { name = name ^ (if caught then "_caught" else "_clean"); caught; renames = renames choice; definitions = stubs @ extra choice @ [ f (make choice) ]; mutation = None;
      type_declarations = []; types = []; compared = [] }
  in
  [ one true capturing; one false harmless ]

(* One fixture, no near miss made beside it: [definitions ()], beside the
   stubs. *)
let unpaired ?(renames = []) ?mutation ?(typed = untyped) ~caught name definitions =
  next_id := ids_after_stubs;
  let type_declarations, types, compared = typed in
  { name; caught; renames; mutation; definitions = stubs @ definitions (); type_declarations; types; compared }

let while_loop condition statements = node (While { condition; body = block statements })
let for_loop item items statements = node (For { item = node (Binding item); items; body = block statements })

(* A module's file-level definitions (reader.ml's rewrite of each
   unqualified read of one to `M.name`), read by the reader itself from a
   flat tree, so the rewrite is what the check holds: `f` (in the braces)
   reads the file-level `g` as a callee and as a value it passes to
   `M.apply` beside a lambda. [lambda_binder] names that lambda's
   parameter, which it calls: `v` is the near miss; `g` shadows the file-level `g`, which the
   reader refuses (Private_name_bound). The fixture takes the reader's
   output anyway, the rewrite planted where the refusal stands: the read
   it qualified reaches the lambda's `g`, and the check must catch it. *)
let file_level_reads ~lambda_binder =
  let flat_id = ref 10000 in
  let flat ?(attributes = []) kind children =
    incr flat_id;
    { Flat_tree.id = !flat_id; kind; span = None; attributes; children }
  in
  let ident raw = flat ~attributes:[ ("raw", raw) ] "e-ident" [] in
  let apply callee arguments = flat "e-apply" (ident callee :: arguments) in
  let lambda parameter body = flat "e-lambda" [ flat "args" [ flat ~attributes:[ ("raw", parameter) ] "p-ident" [] ]; body ] in
  let decl name value = flat "s-decl" [ flat ~attributes:[ ("raw", name) ] "p-ident" []; value ] in
  let ty name = flat ~attributes:[ ("name", name) ] "ty" [] in
  let ty_var raw = flat ~attributes:[ ("raw", raw) ] "ty-var" [] in
  let anno name annotation = flat ~attributes:[ ("name", name) ] "s-type-anno" [ annotation ] in
  let f_body = apply "M.h2" [ apply "g" [ ident "x" ]; apply "M.apply" [ lambda lambda_binder (apply lambda_binder [ ident "x" ]); ident "g" ] ] in
  let block =
    flat "s-type-decl"
      [ flat ~attributes:[ ("name", "M") ] "header" []; flat "ty-tag-union" [ flat "tags" [] ];
        flat "associated" [ anno "f" (flat "ty-fn" [ ty "U8"; ty "U8" ]); decl "f" (lambda "x" f_body) ] ]
  in
  let file =
    { Flat_tree.path = "M.roc";
      root =
        flat "file"
          [ flat "type-mod" [];
            flat "statements" [ block; anno "g" (flat "ty-fn" [ ty_var "a"; ty_var "a" ]); decl "g" (lambda "y" (ident "y")) ] ] }
  in
  let refusals = Refusal.collector () in
  match Reader.roc_module refusals ~source:[||] file with
  | Some m ->
    let refused = List.map (fun (r : Refusal.t) -> r.kind) (Refusal.all refusals) in
    let expected = if lambda_binder = "g" then [ Refusal.Private_name_bound "g" ] else [] in
    if refused <> expected then begin
      prerr_endline ("name_fixtures: the reader's refusals of file_level_reads (" ^ lambda_binder ^ ") are not the expected ones");
      exit 1
    end;
    m.definitions
  | None ->
    prerr_endline "name_fixtures: the reader read no module for file_level_reads";
    exit 1

let fixtures =
  List.concat
    [ (* Round 7, P1: a while body binds the var's spelling after its last
         assignment; the loop call's argument reads it. The transpiler primes
         a var spelled as a plain binding of its definition (`y'`,
         translate.ml's definition_var_renames), so these var-over-binding
         fixtures pin the var onto that spelling by names.txt, which comes
         first: a hand rename is how such a capture can still be written. *)
      pair "r7_p1_while_call" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"z" (fun n ->
          block [ var "$y" (variable "x"); while_loop (variable "c") [ set "$y" (call "g" [ variable "$y" ]); bind n (variable "x"); value (call "h" [ variable n ]) ]; value (variable "$y") ]);
      (* P2: the same in a fold; its closing accumulator reads it. *)
      pair "r7_p2_fold_result" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"z" (fun n ->
          block [ var "$y" (variable "x"); for_loop "item" (variable "xs") [ set "$y" (variable "item"); bind n (variable "x"); value (call "h" [ variable n ]) ]; value (variable "$y") ]);
      (* P3: a while body ending in a match whose one continuing branch binds y. *)
      pair "r7_p3_continuing_branch_in_loop" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"v" (fun n ->
          block
            [ var "$y" (variable "x");
              while_loop (variable "c")
                [ set "$y" (call "g" [ variable "$y" ]);
                  value (ok_err_match ~scrutinee:(variable "r") ~ok_binder:n ~ok_body:(call "h" [ variable n ]) ~err_body:(node (Return_expression (variable "e")))) ];
              value (variable "$y") ]);
      (* P4: P1 with $y renamed onto t, and a plain t in the body. *)
      pair "r7_p4_renamed_var_in_loop" ~renames:(fun _ -> [ ("M.f:$y", "t") ]) ~capturing:"t" ~harmless:"z" (fun n ->
          block [ var "$y" (variable "x"); while_loop (variable "c") [ set "$y" (call "g" [ variable "$y" ]); bind n (variable "x"); value (call "h" [ variable n ]) ]; value (variable "$y") ]);
      (* P5: M.max_depth renamed onto limit beside M.limit: M.max_depth's
         reads reach the later `let limit`. *)
      pair "r7_p5_module_level" ~renames:(fun target -> [ ("M.max_depth", target) ]) ~capturing:"limit" ~harmless:"depth_limit"
        ~extra:(fun _ -> [ value_definition "max_depth" (text "a"); value_definition "limit" (text "b") ])
        (fun _ -> block [ value (call "h2" [ variable "x"; own_read "max_depth" ]) ]);
      (* P6: a var renamed onto loop_1' beside a plain loop_1: the loop
         function is primed once, onto the var's spelling. *)
      pair "r7_p6_primed_rename" ~renames:(fun target -> [ ("M.f:$z", target) ]) ~capturing:"loop_1'" ~harmless:"w" (fun _ ->
          block
            [ var "$z" (variable "g"); bind "loop_1" (variable "x"); var "$y" (variable "x");
              while_loop (variable "c") [ set "$y" (call "apply" [ variable "$z"; variable "$y" ]) ];
              value (call "h2" [ variable "$y"; variable "loop_1" ]) ]);
      (* P7: M.Where.is_eq renamed onto where_equal, read under a local where_equal. *)
      pair "r7_p7_nominal_function" ~renames:(fun _ -> [ ("M.Where.is_eq", "where_equal") ]) ~capturing:"where_equal" ~harmless:"other"
        ~extra:(fun _ -> [ definition "Where.is_eq" (function_type [ type_variable "a"; type_variable "b" ] (type_variable "a")) [ "v"; "w" ] (variable "v") ])
        (fun n ->
          block
            [ bind n (variable "h2");
              value (node (Call { callee = node (Variable { qualifier = Some "M.Where"; base = "is_eq" }); arguments = [ variable "x"; variable "x" ] })) ]);
      (* P8: advance(x) unqualified, M.advance renamed onto next_state and
         M.other onto advance: the call reaches other. The near miss reads
         M.advance qualified. *)
      pair "r7_p8_unqualified_renamed_call"
        ~renames:(fun _ -> [ ("M.advance", "next_state"); ("M.other", "advance") ])
        ~capturing:"advance" ~harmless:"M.advance"
        ~extra:(fun _ ->
          [ definition "advance" (function_type [ type_variable "a" ] (type_variable "a")) [ "v" ] (call "g" [ variable "v" ]);
            definition "other" (function_type [ type_variable "a" ] (type_variable "a")) [ "v" ] (variable "v") ])
        (fun n -> block [ value (node (Call { callee = (if n = "advance" then variable "advance" else own_read "advance"); arguments = [ variable "x" ] })) ]);
      (* Round 6, 1: two vars renamed onto one name. *)
      pair "r6_two_vars_one_name" ~renames:(fun target -> [ ("M.f:$a", "t"); ("M.f:$b", target) ]) ~capturing:"t" ~harmless:"u" (fun _ ->
          block [ var "$a" (variable "x"); var "$b" (variable "x"); set "$b" (call "g" [ variable "$b" ]); value (call "h2" [ variable "$a"; variable "$b" ]) ]);
      (* Round 6, 2: a shadowing var beside the module's own name read qualified. *)
      pair "r6_var_beside_own_qualified" ~capturing:"later" ~harmless:"initializer only"
        ~extra:(fun _ -> [ value_definition "limit" (text "b") ])
        (fun n ->
          block
            ([ var "$limit" (own_read "limit"); set "$limit" (call "g" [ variable "$limit" ]) ]
            @ (if n = "later" then [ value (call "h2" [ variable "$limit"; own_read "limit" ]) ] else [ value (call "h" [ variable "$limit" ]) ])
            @ [ value (variable "x") ]));
      (* Round 6, 3: a plain `type` (OCaml type_) beside $a renamed onto type_. *)
      pair "r6_keyword_rename" ~renames:(fun target -> [ ("M.f:$a", target) ]) ~capturing:"type_" ~harmless:"kind" (fun _ ->
          block [ bind "type" (variable "x"); var "$a" (variable "x"); set "$a" (call "g" [ variable "$a" ]); value (call "h2" [ variable "type"; variable "$a" ]) ]);
      (* Round 6, 3: a bare rename (count -> n) beside a plain n. *)
      pair "r6_bare_rename" ~renames:(fun _ -> [ ("count", "n") ]) ~capturing:"n" ~harmless:"m" (fun n ->
          block [ bind n (variable "x"); var "$count" (variable "x"); set "$count" (call "g" [ variable "$count" ]); value (call "h2" [ variable n; variable "$count" ]) ]);
      (* Round 5, 1: $a renamed onto b beside var $b. *)
      pair "r5_rename_onto_var" ~renames:(fun target -> [ ("M.f:$a", target) ]) ~capturing:"b" ~harmless:"c2" (fun _ ->
          block [ var "$a" (variable "x"); var "$b" (variable "x"); set "$b" (call "g" [ variable "$b" ]); value (call "h2" [ variable "$a"; variable "$b" ]) ]);
      (* Round 7, 6 (M9): a continuing branch binding x, then the parameter x read. *)
      pair "r7_continuing_branch_over_parameter" ~capturing:"x" ~harmless:"v" (fun n ->
          block
            [ value (ok_err_match ~scrutinee:(variable "r") ~ok_binder:n ~ok_body:(call "g" [ variable n ]) ~err_body:(node (Return_expression (variable "e"))));
              value (call "h" [ variable "x" ]) ]);
      (* Round 7, 6 (M11): a guard reading the parameter k under var $k. *)
      pair "r7_guard_under_var" ~renames:(fun _ -> [ ("M.f:$k", "k") ]) ~capturing:"k" ~harmless:"c" (fun n ->
          block
            [ var "$k" (variable "c");
              set "$k" (call "g" [ variable "$k" ]);
              value
                (node
                   (Match
                      { scrutinee = variable "x";
                        branches =
                          [ { pattern = node (Binding "v"); guard = Some (variable n); body = call "h2" [ variable "v"; variable "$k" ] };
                            { pattern = node Wildcard; guard = None; body = variable "x" } ] })) ]);
      (* Round 7, 6 (M6): $y assigned, never read, under a plain y. *)
      pair "r7_assigned_under_plain" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"w" (fun n ->
          block [ var "$y" (variable "x"); bind n (variable "x"); set "$y" (call "g" [ variable "x" ]); value (call "h" [ variable n ]) ]);
      (* Round 7, 6 (M13): a for item y, and $y read in the body. *)
      pair "r7_for_item_over_var" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"item" (fun n ->
          block [ var "$y" (variable "x"); for_loop n (variable "xs") [ value (call "h" [ variable "$y" ]); value (node (Record { base = None; fields = [] })) ]; value (variable "$y") ]);
      (* Round 7, 6 (M16): a branch binding y, and $y read in it. *)
      pair "r7_branch_over_var" ~renames:(fun _ -> [ ("M.f:$y", "y") ]) ~capturing:"y" ~harmless:"v" (fun n ->
          block [ var "$y" (variable "x"); value (ok_err_match ~scrutinee:(variable "r") ~ok_binder:n ~ok_body:(call "h" [ variable "$y" ]) ~err_body:(variable "$y")) ]);
      (* Round 7, 2: M.helper renamed onto ref, beside a ref var. No silent
         form: `ref` then names a non-ref, and `:=` and `!` fail to type, so
         the build refuses it before the checker runs. Here the near miss
         only, a ref var beside M.helper renamed onto reference. *)
      [ unpaired "r7_module_value_onto_ref_clean" ~caught:false ~renames:[ ("M.helper", "reference") ] (fun () ->
            [ value_definition "helper" (text "a"); f (block [ var "$a" (variable "x"); set_in_if [ set "$a" (call "g" [ variable "$a" ]) ]; value (variable "$a") ]) ]) ];
      (* The translation-check review, A: a Roc name spelled as a generated
         one (loop_1, renamed onto first) read in a loop body took the loop
         function's label. Generated reads are keyed by the emitter's own
         nodes now: the read is the Roc's, and checks clean. *)
      [ unpaired "review_generated_spelling_clean" ~caught:false ~renames:[ ("loop_1", "first") ] (fun () ->
            [ f (block [ bind "loop_1" (variable "x"); var "$y" (variable "x");
                         while_loop (variable "c") [ set "$y" (call "h2" [ variable "$y"; variable "loop_1" ]) ]; value (variable "$y") ]) ]) ];
      (* Review, B: alternatives binding one name; OCaml's or-pattern shares
         one ident, which the first alternative's node labels. *)
      [ unpaired "review_alternatives_clean" ~caught:false (fun () ->
            [ f (block [ value (node (Match { scrutinee = variable "r"; branches = [
                  { pattern = node (Alternatives [ node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding "v") ] }); node (Tag_pattern { tag = "Err"; payloads = [ node (Binding "v") ] }) ]);
                    guard = None; body = call "h" [ variable "v" ] } ] })) ]) ]) ];
      (* Review, C: versions of a var. The assignment's binder dropped from
         the output (planted): `h(b)` then reads the stale first version. *)
      (let stale mutation name =
         unpaired name ~caught:(mutation <> None) ?mutation (fun () ->
             [ f (block [ var "$b" (variable "x"); set "$b" (call "g" [ variable "$b" ]); value (call "h" [ variable "$b" ]) ]) ])
       in
       [ stale (Some ("let b = (g (b)) in", "let _ = (g (b)) in")) "review_stale_version_caught"; stale None "review_stale_version_clean" ]);
      (* Review, D: a local recursive lambda named like the module's g. Roc's
         scoping puts the local in its own body (Can.zig:10048, 10100): `let
         rec`. Planted: the `rec` dropped, so the call reaches the module's g. *)
      (let local_recursion mutation name =
         unpaired name ~caught:(mutation <> None) ?mutation (fun () ->
             [ f (block [ bind "g" (node (Lambda { parameters = [ node (Binding "n") ]; body = call "g" [ variable "n" ] })); value (call "g" [ variable "x" ]) ]) ])
       in
       [ local_recursion (Some ("let rec g = ", "let     g = ")) "review_local_recursion_caught"; local_recursion None "review_local_recursion_clean" ]);
      (* The model's deletion (docs/PLAN.md, "Deleting the model"): a local
         renamed onto `not`, which `!c` then calls. *)
      pair "names_local_onto_not" ~renames:(fun target -> [ ("neg", target) ]) ~capturing:"not" ~harmless:"negate" (fun _ ->
          block [ bind "neg" (variable "h"); value (call "h2" [ call "neg" [ variable "x" ]; node (Not (variable "c")) ]) ]);
      (* A module value renamed onto `not`. *)
      pair "names_module_value_onto_not" ~renames:(fun target -> [ ("M.flip", target) ]) ~capturing:"not" ~harmless:"flip_it"
        ~extra:(fun _ -> [ definition "flip" (function_type [ type_variable "a" ] (type_variable "a")) [ "v" ] (variable "v") ])
        (fun _ -> block [ value (call "h2" [ variable "x"; node (Not (variable "c")) ]) ]);
      (* The delete-model review, 1: M.max_depth renamed onto limit beside
         M.limit, read in between: the module's own read is right, but the
         later `let limit` hides M.max_depth from every other module. *)
      pair "rv_dup_exported" ~renames:(fun target -> [ ("M.max_depth", target) ]) ~capturing:"limit" ~harmless:"depth_limit"
        ~extra:(fun _ -> [ value_definition "max_depth" (text "a"); value_definition "uses" (own_read "max_depth"); value_definition "limit" (text "b") ])
        (fun _ -> block [ value (variable "x") ]);
      (* A derived equality: M.Kind compared with `==` gets `kind_is_eq`,
         emitted before the definitions and called unqualified. A local
         spelled kind_is_eq captures the call; a definition spelled so
         hides the export. Each beside a near miss spelled kind_equal. *)
      (let kind =
         { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Kind"; type_parameters = [];
           definition = node (Type_tag_union [ { tag_name = "On"; payload_types = [] }; { tag_name = "Off"; payload_types = [] } ]) }
       in
       let typed = ([ kind ], [ (7, "[Off, On]") ], [ "M.Kind" ]) in
       let same body = definition "same" (function_type [ type_name "M.Kind"; type_name "M.Kind" ] (type_name "Bool")) [ "a"; "b" ] body in
       let compare_kinds () = node (Binary { operator = Equal; left = typed_node 7 (Variable { qualifier = None; base = "a" }); right = variable "b" }) in
       let always_true () = node (Lambda { parameters = [ node (Binding "v"); node (Binding "w") ]; body = node (Tag "True") }) in
       let local name ~caught =
         unpaired name ~caught ~typed (fun () -> [ same (block [ bind (if caught then "kind_is_eq" else "kind_equal") (always_true ()); value (compare_kinds ()) ]) ])
       in
       let top_level name ~caught =
         unpaired name ~caught ~typed (fun () ->
             [ same (compare_kinds ());
               definition (if caught then "kind_is_eq" else "kind_equal") (function_type [ type_variable "a"; type_variable "b" ] (type_name "Bool")) [ "v"; "w" ] (node (Tag "True")) ])
       in
       [ local "names_local_is_eq_caught" ~caught:true; local "names_local_is_eq_clean" ~caught:false;
         top_level "names_definition_is_eq_caught" ~caught:true; top_level "names_definition_is_eq_clean" ~caught:false ]);
      (* A Roc local spelled `not`. *)
      pair "names_roc_local_not" ~capturing:"not" ~harmless:"flip" (fun n ->
          block [ bind n (variable "h"); value (call "h2" [ call n [ variable "x" ]; node (Not (variable "c")) ]) ]);
      (* Two ref vars renamed onto one name. *)
      pair "names_two_refs_one_name" ~renames:(fun target -> [ ("M.f:$a", "t"); ("M.f:$b", target) ]) ~capturing:"t" ~harmless:"u" (fun _ ->
          block
            [ var "$a" (variable "x"); var "$b" (variable "x");
              set_in_if [ set "$a" (call "g" [ variable "$a" ]); set "$b" (call "g" [ variable "$b" ]) ];
              value (call "h2" [ variable "$a"; variable "$b" ]) ]);
      (* The fault order check (transpiler/checks/fault_order.ml): two operands that
         each raise Fault, bound in source order by totality.ml's rule, so
         the output checks clean. With that rule broken (a `?` counted as
         never raising) both sit unbound in one application, and the check
         fails this fixture. *)
      (let fault_try = node (Type_apply { constructor = "Try"; arguments = [ type_name "U8"; type_name "Str" ] }) in
       let own_call name arguments = node (Call { callee = own_read name; arguments }) in
       let tried e = node (Try_or_return e) in
       [ unpaired "faults_two_operands_clean" ~caught:false (fun () ->
             [ definition "fails" (function_type [ type_name "U8" ] fault_try) [ "x" ]
                 (node (Call { callee = node (Tag "Err"); arguments = [ text "no" ] }));
               definition "both" (function_type [ type_name "U8" ] fault_try) [ "x" ]
                 (node (Call { callee = node (Tag "Ok"); arguments = [ own_call "h2" [ tried (own_call "fails" [ variable "x" ]); tried (own_call "fails" [ variable "x" ]) ] ] })) ]);
         (* Its capture: one faulting operand beside a literal, so nothing
            is bound, and the literal planted as a second raise of Fault
            (an emitter that dropped the binding). *)
         unpaired "faults_two_operands_caught" ~caught:true ~mutation:("\"abcdefghijklmnopqrst\"", "(raise (Fault \"xxxx\"))") (fun () ->
             [ definition "fails" (function_type [ type_name "U8" ] fault_try) [ "x" ]
                 (node (Call { callee = node (Tag "Err"); arguments = [ text "no" ] }));
               definition "both" (function_type [ type_name "U8" ] fault_try) [ "x" ]
                 (node (Call { callee = node (Tag "Ok"); arguments = [ own_call "h2" [ tried (own_call "fails" [ variable "x" ]); text "abcdefghijklmnopqrst" ] ] })) ]) ]);
      (* A lambda's own vars (Var_capture refuses only vars declared outside
         it): `step = |v| { var $at = v; while c { $at = g($at) }; $at }`,
         called. *)
      [ unpaired "lambda_own_var_clean" ~caught:false (fun () ->
            [ f
                (block
                   [ bind "step"
                       (node
                          (Lambda
                             { parameters = [ node (Binding "v") ];
                               body = block [ var "$at" (variable "v"); while_loop (variable "c") [ set "$at" (call "g" [ variable "$at" ]) ]; value (variable "$at") ] }));
                     value (call "step" [ variable "x" ]) ]) ]) ];
      (* File-level definitions, through the reader (file_level_reads). *)
      [ unpaired "reader_file_level_reads_clean" ~caught:false (fun () -> file_level_reads ~lambda_binder:"v");
        unpaired "reader_file_level_reads_caught" ~caught:true (fun () -> file_level_reads ~lambda_binder:"g") ] ]

let () =
  match Sys.argv with
  | [| _; out |] ->
    Provenance.start_recording ();
    let expected =
      List.map
        (fun fixture ->
          let m = { module_name = "M"; type_declarations = fixture.type_declarations; definitions = fixture.definitions; expects = 0; imports = [] } in
          let declared = Equality.declared_types [ m ] in
          let environment = environment ~types:fixture.types ~declared fixture.renames in
          let environment = { environment with faults = Faults.decide ~cut_over:[] ~entries:[] ~fragments:[] ~modules:[ (m, m.definitions) ] } in
          let names = environment.names in
          let from = Equality.Module "M" in
          let derived = Equality.functions_text ~cut_over:[] ~from names declared fixture.compared in
          (match Emit.module_text ?derived environment ~roc_name:(fixture.name ^ ".roc") ~fragments:[] m with
           | Some text ->
             let text, entries = Provenance.splice_names text in
             let text =
               match fixture.mutation with
               | None -> text
               | Some (planted, replacement) ->
                 (* One place, the same length, so every offset holds. *)
                 let at = ref (-1) and count = ref 0 in
                 String.iteri (fun i _ -> if i + String.length planted <= String.length text && String.sub text i (String.length planted) = planted then (incr count; at := i)) text;
                 if !count <> 1 || String.length planted <> String.length replacement then begin
                   prerr_endline (Printf.sprintf "name_fixtures: %s: %S is in the text %d times (once wanted), or its replacement's length differs" fixture.name planted !count);
                   exit 1
                 end;
                 String.sub text 0 !at ^ replacement ^ String.sub text (!at + String.length planted) (String.length text - !at - String.length planted)
             in
             let path = Filename.concat out fixture.name in
             Out_channel.with_open_bin (path ^ ".ml") (fun c -> Out_channel.output_string c text);
             Out_channel.with_open_bin (path ^ ".names") (fun c -> Out_channel.output_string c (Provenance.table_text entries))
           | None ->
             List.iter (fun (r : Refusal.t) -> prerr_endline (Refusal.kind_text r.kind)) (Refusal.all environment.refusals);
             prerr_endline ("name_fixtures: " ^ fixture.name ^ " was refused");
             exit 1);
          Printf.sprintf "%s %s\n" fixture.name (if fixture.caught then "caught" else "clean"))
        fixtures
    in
    Out_channel.with_open_bin (Filename.concat out "expected.txt") (fun c -> List.iter (Out_channel.output_string c) expected)
  | _ ->
    prerr_endline "usage: name_fixtures.exe <out folder>";
    exit 2
