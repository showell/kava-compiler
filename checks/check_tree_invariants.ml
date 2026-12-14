(* Hand-written, not generated. Gate 3's tree check: its rules are
   tree_invariants.ml's (a library, so the unit tests plant faults in them),
   and this driver runs them on every input of the folders given.

     check_tree_invariants.exe <folder>... *)

open Tree_invariants

let read path = In_channel.with_open_bin path In_channel.input_all

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map Oracle_compare.inputs folders in
    let positions = ref 0 and keys = ref 0 and spans = ref 0 and bindings = ref 0 and classes = ref 0 in
    let inputs, faults, functions, operators =
      List.fold_left
        (fun (inputs, faults, functions, operators) path ->
          let text = read path in
          match (Parser.parsed_program text, Lexer.tokens text) with
          | Error _, _ -> (inputs + 1, faults + 1, functions, operators)
          | Ok _, Error _ -> (Printf.printf "tree invariants: %s parses, but its tokens fault\n" path; exit 1)
          | Ok parsed, Ok tokens -> (
            let tree = parsed.tree in
            match (check_function_numbers tree, check_operator_positions tokens tree, check_origins tokens tree, check_operation_keys tree, check_spans tokens tree, check_bindings (Resolve.program parsed Ast.Core), check_classes tree parsed.classes) with
            | held, operators_held, positions_held, keys_held, spans_held, bindings_held, classes_held ->
              classes := !classes + classes_held;
              positions := !positions + positions_held;
              keys := !keys + keys_held;
              spans := !spans + spans_held;
              bindings := !bindings + bindings_held;
              (inputs + 1, faults, functions + held, operators + operators_held)
            | exception Broken why ->
              Printf.printf "tree invariants: %d inputs held; %s breaks one: %s\n" inputs path why;
              exit 1))
        (0, 0, 0, 0) all
    in
    if inputs = 0 then (print_endline "tree invariants: no inputs"; exit 1);
    if functions = 0 || operators = 0 || !positions = 0 || !keys = 0 || !spans = 0 || !bindings = 0 || !classes = 0 then
      (Printf.printf "tree invariants: %d inputs, %d functions, %d operators, %d positions, %d operation keys, %d spans, %d bindings, %d classes: a rule checked nothing\n" inputs functions operators !positions !keys !spans !bindings !classes; exit 1);
    Printf.printf "tree invariants: %d inputs (%d parse faults), %d functions, %d operators, %d positions, %d operation keys, %d spans, %d bindings, %d classes hold\n" inputs faults functions operators !positions !keys !spans !bindings !classes
  | _ ->
    prerr_endline "usage: check_tree_invariants.exe <folder>...";
    exit 2
