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
          let counted = Program_facts.Node_table.create 64 in
          let nodes = Counted_tree.expressions tree in
          List.iter
            (fun (e : Counted_tree.expression) ->
              match e.form with
              | Counted (c, inner) ->
                  Program_facts.Node_table.replace counted e.source ();
                  tallied (decision c);
                  check (program ^ ": a counted node's decision is String_counts' action") (decision c = String_counts.action counts e.source && inner.source == e.source)
              | _ -> ())
            nodes;
          List.iter
            (fun (e : Counted_tree.expression) ->
              if not (Program_facts.Node_table.mem counted e.source) then
                check (program ^ ": a node the tree leaves uncounted has no action") (String_counts.action counts e.source = Nothing))
            nodes;
          Tree_nodes.iter
            (function
              | Tree_nodes.An_expression e when String_counts.action counts e <> Nothing ->
                  check (program ^ ": a node String_counts acts on is counted in the tree") (Program_facts.Node_table.mem counted e)
              | _ -> ())
            read.compilers_tree.statements)

let () =
  let compiled = String.split_on_char '\n' (In_channel.with_open_bin "../oracles/wasm/x86_compiled.txt" In_channel.input_all) in
  List.iter (fun line -> if line <> "" then held_both_ways (Filename.concat ".." line)) compiled;
  List.iter
    (fun (action : String_counts.action) ->
      let n = Option.value ~default:0 (Hashtbl.find_opt tallies action) in
      Printf.printf "%s: %d counted nodes\n" (String_counts.action_text action) n;
      check (String_counts.action_text action ^ " is met in the programs x86 compiles") (n > 0))
    [ Share; Drop_after; Share_drop_after; Held; Share_held ];
  finish "COUNTED TREE"
