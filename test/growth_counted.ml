(* growth_counted.exe: one compiler workload at a size, for
   scripts/compiler_growth.shale, which runs it under callgrind and counts
   only the instructions inside [counted_work] (--toggle-collect). Counts, not
   CPU time: the same on every run, so a busy box cannot move a verdict, and
   they see a square scan that allocates nothing, which words miss.

     growth_counted.exe <probe> <n>

   Each probe's input is built and read outside [measured]; the work held
   runs once inside [counted_work], from a settled heap. *)

open Middle

(* A settled heap first, so a collection the input's build left owing is
   not counted against the work. *)
let[@inline never] counted_work (work : unit -> unit) = work ()

let measured work =
  Gc.full_major ();
  counted_work work

(* claims_measured: a size of n roots over n parameters, each found by a
   table (test_middle.ml holds its outcome). *)
let claimed n =
  let names = List.init n (fun i -> Printf.sprintf "p%d" i) in
  Printf.sprintf "function f(%s): i64 cost linear(%s) {\n  return 0;\n}\nsize f(%s) {\n  return [%s];\n}\nconsole.log(1);\n"
    (String.concat ", " (List.map (fun name -> name ^ ": i64") names)) (String.concat " + " names) (String.concat ", " names) (String.concat ", " names)

(* read's and typed's: n expects, untyped and typed. *)
let expects ~typed n =
  (if typed then "const a: number = 1;\n" else "const a = 1;\n") ^ String.concat "" (List.init n (fun _ -> "expect a + 1 === 2;\n")) ^ "console.log(a);\n"

(* The escape analyses' and Lower_refusals' programs (growth_shapes.ml),
   by name. *)
let shapes =
  Growth_shapes.
    [ ("loop_chain", loop_chain); ("call_chain", call_chain); ("ring", ring); ("nested", nested); ("appends", appends);
      ("nested_contents", nested_contents); ("linked_chain", linked_chain); ("linked_ring", linked_ring); ("wide", wide);
      ("many_params", many_params) ]

let probes = "the probes are resolved, claims, read, typed, escapes:<shape> and refusals:<shape>, a shape one of " ^ String.concat ", " (List.map fst shapes)

let shape_of name n =
  match List.assoc_opt name shapes with Some make -> make n | None -> failwith ("growth_counted: no shape " ^ name ^ "; " ^ probes)

(* Kava's read of [text] and the lowering's facts, as the escapes tests
   take them. *)
let analysed text =
  match Wasm_lowering.Program_module.analysed ~file:"plant.kava" ~exports:[] text with
  | Ok (read, facts, _) -> (read, facts)
  | Error why -> failwith ("growth_counted: the program stopped: " ^ why)

(* The resolved-tree compare's work on one input (checks/compare_resolved_trees.ml):
   n functions of the statements and expressions most inputs use. *)
let functions n =
  String.concat ""
    (List.init n (fun i ->
         Printf.sprintf "function f%d(a) {\n  let x = a + %d;\n  if (x > 2) { return [x, \"s\" + x]; }\n  for (let k = 0; k < 2; k++) { x = x * k; }\n  return { k: x, f: () => x };\n}\nconsole.log(f%d(1).k);\n" i i i))

let () =
  match Sys.argv with
  | [| _; probe; size |] -> (
    let n = int_of_string size in
    match probe with
    | "claims" ->
      let reader = match Kava_reader.read ~file:"t.kava" (claimed n) with Ok facts -> facts | Error refusal -> failwith ("refused: " ^ refusal.why) in
      measured (fun () -> ignore (Rules_on_reader.claims_measured reader : (unit, Refusal.t) result))
    | "read" ->
      let text = expects ~typed:false n in
      measured (fun () -> match Kava_program.read ~file:"t.kava" text with Ok read -> ignore (List.length read.expect_traps) | Error _ -> ())
    | "resolved" ->
      let text = functions n in
      measured (fun () -> ignore (Ast_lines.resolved_lines text))
    | "typed" ->
      let text = expects ~typed:true n in
      measured (fun () -> match Kava_program.typed ~file:"t.kava" text with Ok _ -> () | Error _ -> ())
    | other -> (
      match String.split_on_char ':' other with
      | [ "escapes"; shape ] ->
        let read, facts = analysed (shape_of shape n) in
        let open Wasm_lowering in
        measured (fun () ->
            let e = Escapes.of_program read facts ~values:(Value_records.of_program read facts) in
            ignore (Liveness.of_program read facts e);
            ignore (Pass_reset.proved_loops read facts e (Scalar_sites.of_program read facts e)))
      | [ "refusals"; shape ] ->
        let read, facts = analysed (shape_of shape n) in
        let open Wasm_lowering in
        let open Lowering_facts in
        Program_facts.Node_table.reset facts.kinds;
        measured (fun () -> ignore (Lower_refusals.check facts read.compilers_tree read.program_traps))
      | _ -> failwith ("growth_counted: no probe " ^ other ^ "; " ^ probes)))
  | _ -> failwith ("growth_counted: give a probe and a size; " ^ probes)
