open Harness
open Middle
open Lowering_facts

let decision ({ shares; kept } : Counted_tree.counted) : String_counts.action =
  match shares, kept with
  | true, Given_to_its_place -> Share
  | false, Until_statement_end _ -> Drop_after
  | true, Until_statement_end _ -> Share_drop_after
  | false, Until_scope_end _ -> Held
  | true, Until_scope_end _ -> Share_held
  | false, Given_to_its_place -> Nothing

let tallies : (String_counts.action, int) Hashtbl.t = Hashtbl.create 8

let tallied action = Hashtbl.replace tallies action (1 + Option.value ~default:0 (Hashtbl.find_opt tallies action))

let held_both_ways program =
  match Kava_program.read ~file:(Filename.basename program) (Corpus.read_source program) with
  | Error (refusal : Refusal.t) -> check (program ^ ": kava reads it: " ^ refusal.why) false
  | Ok read -> (
      let read = Comparators.lifted read in
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let counts = X86_lowering.Program_executable.string_counts facts read in
      match Counted_tree.of_program read facts counts with
      | Error (r : Counted_tree.refusal) -> check (program ^ ": the counted tree takes it, not: " ^ r.what) false
      | Ok tree ->
          let decided = Counted_tree.Key_table.create 64 in
          List.iter
            (fun ((c : Counted_tree.counted), key, inner) ->
              check (program ^ ": a node is counted once") (not (Counted_tree.Key_table.mem decided key));
              Counted_tree.Key_table.replace decided key (decision c);
              check (program ^ ": a counted node wraps its own node") (Counted_tree.Key_table.mem decided inner);
              tallied (decision c))
            (Counted_tree.counted_nodes tree);
          let met = Counted_tree.Key_table.create 64 in
          Tree_nodes.iter
            (function
              | Tree_nodes.An_expression e ->
                  let key = Counted_tree.node_key e in
                  let decided_here = Counted_tree.Key_table.find_opt decided key in
                  if decided_here <> None then Counted_tree.Key_table.replace met key ();
                  check (program ^ ": the tree counts each node as String_counts acts on it")
                    (Option.value ~default:String_counts.Nothing decided_here = String_counts.action counts e)
              | _ -> ())
            read.compilers_tree.statements;
          check (program ^ ": every counted node is a node of the program") (Counted_tree.Key_table.length met = Counted_tree.Key_table.length decided))

let () =
  let verdicts = String.split_on_char '\n' (In_channel.with_open_bin "../oracles/wasm/x86_verdicts.txt" In_channel.input_all) in
  let compiled = List.filter_map (fun line -> match String.split_on_char '\t' line with [ program; "compiled" ] -> Some program | _ -> None) verdicts in
  List.iter (fun program -> held_both_ways (Filename.concat "../oracles/wasm/programs" program)) compiled;
  List.iter
    (fun (action : String_counts.action) ->
      let n = Option.value ~default:0 (Hashtbl.find_opt tallies action) in
      Printf.printf "%s: %d counted nodes\n" (String_counts.action_text action) n;
      check (String_counts.action_text action ^ " is met in the programs x86 compiles") (n > 0))
    [ Share; Drop_after; Share_drop_after; Held; Share_held ];
  finish "COUNTED TREE"
