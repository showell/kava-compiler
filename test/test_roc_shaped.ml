(* The hand bridge to the Roc-shaped tree (roc_shaped/roc_shaped.ml): each
   place where the hand Ast's shape differs from the Roc's, converted as
   the Roc's parser builds it (js/roc/Parser.roc, and the `.tree` oracles,
   which print the Roc's tree), each beside its near miss. The whole
   converter is held on the corpus by gate 3's Roc-shaped tree compare
   (driver/compare_roc_shaped_trees.ml: every field and tag, printed by the
   generated AstLines, against every `.tree` oracle), but for the Canvas
   library, which no oracle input reads: the canvas check below holds it.
   The found compare (driver/compare_found.ml) reaches only what U3 reads
   and its Founds show (scopes, slots, catch bindings), so it holds the
   converter much less. *)

open Roc
module R = Roc_shaped_ast

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

(* The program's top-level statements, Roc-shaped. *)
let statements text =
  match Roc_shaped_parser.program_of text R.Core with
  | Ok tree -> Rlist.to_list tree.block_statements
  | Error (fault : Lexer.fault) -> failwith ("the front end refused " ^ text ^ ": " ^ fault.why)

let program text = match Roc_shaped_parser.program_of text R.Core with Ok tree -> tree | Error _ -> failwith ("refused: " ^ text)

let () =
  (* A block's scope and capture: Roc's Scoped(names) and Capture. *)
  let tree = program "let x; function f() { return x; }" in
  check "the program's scope names its declarations" (tree.block_scope = R.Scoped (Rlist.of_list [ "x"; "f" ]));
  check "a scope a function is declared in is Captures" (tree.block_capture = R.Captures);
  check "near miss: one with no function is Captures_nothing" ((program "let x = 1;").block_capture = R.Captures_nothing);
  check "a block naming no declaration is Scoped with no names" ((program "b: { break b; }").block_scope = R.Scoped Rlist.empty);
  check "near miss: a block that declares nothing is Unscoped"
    (match statements "{ x; }" with [ R.Block_statement { block_scope = R.Unscoped; _ } ] -> true | _ -> false);
  check "a block whose function captures it is Captures"
    (match statements "{ let y; const g = () => y; }" with [ R.Block_statement { block_capture = R.Captures; _ } ] -> true | _ -> false);
  (* A declarator's initializer: Initialized or Uninitialized. *)
  check "a declarator without a value is Uninitialized"
    (match statements "let x;" with [ R.Declare (R.Let, ds) ] -> (match Rlist.to_list ds with [ { declarator_init = R.Uninitialized; _ } ] -> true | _ -> false) | _ -> false);
  check "near miss: with a value, Initialized"
    (match statements "const x = 1;" with
     | [ R.Declare (R.Const, ds) ] -> (match Rlist.to_list ds with [ { declarator_init = R.Initialized (R.Number (1., Lexer.Integer)); _ } ] -> true | _ -> false)
     | _ -> false);
  (* Labels: a labelled statement's number, a break's Named or Unlabelled. *)
  check "a labelled block is Labelled with its number, and `break b` names it"
    (match statements "b: { break b; }" with
     | [ R.Labelled (0, R.Block_statement body) ] -> Rlist.to_list body.block_statements = [ R.Break (R.Named 0) ]
     | _ -> false);
  (match statements "a: while (true) { break a; continue; }" with
   | [ R.While { while_body = R.Block_statement body; while_labels; while_order; _ } ] ->
     check "near miss: a labelled loop holds its label itself" (Rlist.to_list while_labels = [ 0 ]);
     check "a while tests first" (while_order = R.Test_first);
     check "`break a` names its label, `continue` none"
       (match Rlist.to_list body.block_statements with [ R.Break (R.Named 0); R.Continue R.Unlabelled ] -> true | _ -> false)
   | _ -> check "a labelled while is a While" false);
  (* A function: its name text, its parameters flat, its locals, its form. *)
  check "near miss: a function assigned to a name takes the name"
    (match statements "f = function () {};" with [ R.Expression (R.Assign (_, R.Set, R.Function { function_name = "f"; _ }, _)) ] -> true | _ -> false);
  (match statements "[function () {}];" with
   | [ R.Expression (R.Array_lit (elements, _)) ] when (match Rlist.to_list elements with [ R.Single (R.Function _) ] -> true | _ -> false) ->
     let definition = match Rlist.to_list elements with [ R.Single (R.Function d) ] -> d | _ -> assert false in
     check "an anonymous function's name is the empty text" (definition.function_name = "");
     check "a function without patterns binds Plain" (definition.function_binding = R.Plain);
     check "its form is Ordinary" (definition.function_form = R.Ordinary)
   | _ -> check "a function expression is Function" false);
  (match statements "function g(a, [b = 1, , ...c], { k: d = 2, ...e }) {}" with
   | [ R.Function_declaration (definition, R.Local { hops = 0; index = 0 }) ] ->
     check "a declared function's name, and its slot beside it" (definition.function_name = "g");
     check "its parameters' names in order" (Rlist.to_list definition.function_parameters = [ "a"; "b"; "c"; "d"; "e" ]);
     check "its locals hold every name its patterns bind"
       (List.for_all (fun n -> List.mem n (Rlist.to_list definition.function_names)) [ "a"; "b"; "c"; "d"; "e" ]);
     (match definition.function_binding with
      | R.Patterned { items; rest = R.No_rest } -> (
        match Rlist.to_list items with
        | [ { parameter_pattern = R.Leaf (R.To_name ("a", _, _)); parameter_default = R.No_default };
            { parameter_pattern = R.Array_pattern (array, R.Rest_of (R.Leaf (R.To_name ("c", _, _)))); parameter_default = R.No_default };
            { parameter_pattern = R.Object_pattern (properties, R.Rest_of (R.Leaf (R.To_name ("e", _, _)))); parameter_default = R.No_default } ] ->
          check "an array pattern's item, default and hole"
            (match Rlist.to_list array with [ R.Item (R.Leaf (R.To_name ("b", _, _)), R.Defaulted (R.Number (1., _))); R.Hole ] -> true | _ -> false);
          check "an object pattern's property, flat: key, pattern, default"
            (match Rlist.to_list properties with
             | [ { property_pattern_key = "k"; property_pattern_pattern = R.Leaf (R.To_name ("d", _, _)); property_pattern_default = R.Defaulted (R.Number (2., _)) } ] -> true
             | _ -> false)
        | _ -> check "three parameters: a name, an array pattern, an object pattern" false)
      | _ -> check "a function with patterns binds Patterned, its own rest No_rest" false)
   | _ -> check "a function declaration is Function_declaration with a local slot" false);
  (* try, catch, finally: a clause is Caught or Uncaught; its binding and the finally block options. *)
  (match statements "try { } catch { } finally { }" with
   | [ R.Try { handler = R.Caught clause; finalizer = Some _; _ } ] -> check "`catch` alone binds nothing" (clause.catch_parameter = None)
   | _ -> check "try with catch and finally" false);
  check "near miss: `catch (e)` binds e, and no finally is None"
    (match statements "try { } catch (e) { }" with
     | [ R.Try { handler = R.Caught { catch_parameter = Some (R.Leaf (R.To_name ("e", _, _))); _ }; finalizer = None; _ } ] -> true
     | _ -> false);
  check "a try with no catch is Uncaught"
    (match statements "try { } finally { }" with [ R.Try { handler = R.Uncaught; _ } ] -> true | _ -> false);
  (* switch: a case's test, None for default. *)
  check "a case tests its value, `default` nothing"
    (match statements "switch (1) { case 2: break; default: }" with
     | [ R.Switch switch ] -> (
       match Rlist.to_list switch.switch_cases with
       | [ { case_test = Some (R.Number (2., _)); case_statements }; { case_test = None; _ } ] -> Rlist.to_list case_statements = [ R.Break R.Unlabelled ]
       | _ -> false)
     | _ -> false);
  (* for: Always and No_update for the missing parts. *)
  check "a for loop with no test and no update"
    (match statements "for (;;) { break; }" with [ R.For { for_test = R.Always; for_update = R.No_update; _ } ] -> true | _ -> false);
  check "near miss: a test and an update"
    (match statements "for (let i = 0; i < 2; i++) {}" with [ R.For { for_test = R.Tested _; for_update = R.Updated _; _ } ] -> true | _ -> false);
  (* A template's pieces, values and places, as Rlists. *)
  check "a template's texts and values"
    (match statements "`a${b}c`;" with
     | [ R.Expression (R.Template (texts, values, places)) ] ->
       Rlist.to_list texts = [ "a"; "c" ] && Rlist.len values = 1 && Rlist.len places = 1
     | _ -> false);
  (* An object literal's field and spread. *)
  check "an object literal's field, flat, and its spread"
    (match statements "x = { k: 1, ...y };" with
     | [ R.Expression (R.Assign (_, _, R.Object_lit parts, _)) ] -> (
       match Rlist.to_list parts with [ R.Field { property_key = "k"; property_value = R.Number (1., _) }; R.Object_spread (R.Name ("y", _, _), _) ] -> true | _ -> false)
     | _ -> false);
  (* The library reaches the hand front end: canvas's globals resolve. *)
  check "the canvas library's globals are Global"
    (match Roc_shaped_parser.program_of "fill;" R.Canvas with
     | Ok tree -> (match Rlist.to_list tree.block_statements with [ R.Expression (R.Name ("fill", R.Global _, _)) ] -> true | _ -> false)
     | Error _ -> false);
  check "near miss: in the core, `fill` is Undeclared"
    (match statements "fill;" with [ R.Expression (R.Name ("fill", R.Undeclared, _)) ] -> true | _ -> false);
  (* A fault passes through as the front end gives it. *)
  check "a fault is the front end's"
    (match Roc_shaped_parser.program_of "let = ;" R.Core with Error (fault : Lexer.fault) -> fault.position.line = 1 | Ok _ -> false);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
