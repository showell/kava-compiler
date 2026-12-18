(* growth_counted.exe: workloads at sizes, for scripts/compiler_growth.shale
   and scripts/linear_time_tripwires.shale, which run it once under
   callgrind (--instr-atstart=no --collect-atstart=no) and read each
   workload's instructions from the dump its counting leaves
   (counted_stubs.c). Counts, not CPU time: the same on every run, so a busy
   box cannot move a verdict, and they see a square scan that allocates
   nothing, which words miss.

     growth_counted.exe <probe>:<n> ...

   Each probe's input is built and read uninstrumented (callgrind runs it
   near native speed), then its workload runs once, from a compacted heap
   holding that input alone, counted alone (the collector's work left out:
   counted_stubs.c) and dumped under the label
   `<probe>:<n>`. Before
   counting a workload it prints `counting <label>`, so a runaway is named
   by the last such line. *)

open Middle

external counting_start : unit -> unit = "growth_counting_start"
external counting_stop : string -> bool -> unit = "growth_counting_stop"

(* claims_measured: a size of n roots over n parameters, each found by a
   table (test_middle.ml holds its outcome). *)
let claimed n =
  let names = List.init n (fun i -> Printf.sprintf "p%d" i) in
  Printf.sprintf "function f(%s): i64 cost linear(%s) {\n  return 0;\n}\nsize f(%s) {\n  return [%s];\n}\nconsole.log(1);\n"
    (String.concat ", " (List.map (fun name -> name ^ ": i64") names)) (String.concat " + " names) (String.concat ", " names) (String.concat ", " names)

(* read's and typed's: n expects, untyped and typed. *)
let expects ~typed n =
  (if typed then "const a: number = 1;\n" else "const a = 1;\n") ^ String.concat "" (List.init n (fun _ -> "expect a + 1 === 2;\n")) ^ "console.log(a);\n"

(* typed's return chain: n functions with no result type, each passing on
   the next one's call, the last one void (the x25 review's G1). *)
let return_chain n =
  "let n: i64 = 0;\n"
  ^ String.concat "" (List.init (n - 1) (fun i -> Printf.sprintf "function f%d() { return f%d(); }\n" i (i + 1)))
  ^ Printf.sprintf "function f%d() { n += 1; }\nf0();\nconsole.log(n);\n" (n - 1)

(* The escape analyses' and Lower_refusals' programs (growth_shapes.ml),
   by name. *)
let shapes =
  Growth_shapes.
    [ ("loop_chain", loop_chain); ("call_chain", call_chain); ("ring", ring); ("nested", nested); ("appends", appends);
      ("nested_contents", nested_contents); ("linked_chain", linked_chain); ("linked_ring", linked_ring); ("wide", wide);
      ("many_params", many_params); ("integer_chain", integer_chain); ("integer_body", integer_body); ("wide_calls", wide_calls) ]

let probes = "the probes are resolved, claims, typed, return_chain, reader:<shape>, escapes:<shape>, refusals:<shape>, planner:<shape>, wasm:<shape>, x86:<shape>, x86-uninlined:<shape> and js:<path>, a shape one of " ^ String.concat ", " (List.map fst shapes)

let shape_of name n =
  match List.assoc_opt name shapes with Some make -> make n | None -> failwith ("growth_counted: no shape " ^ name ^ "; " ^ probes)

(* Kava's read of [text] and the lowering's facts, as the escapes tests
   take them. *)
let analysed text =
  match Wasm_lowering.Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Ok (read, facts, _) -> (read, facts)
  | Error why -> failwith ("growth_counted: the program stopped: " ^ why)

(* Kava's read of [text], for a backend's probe. *)
let read_of text =
  match Kava_program.read ~file:"plant.kava" text with
  | Ok read -> read
  | Error (refusal : Refusal.t) -> failwith ("growth_counted: kava refused the program: " ^ refusal.why)

(* The resolved-tree compare's work on one input (checks/compare_resolved_trees.ml):
   n functions of the statements and expressions most inputs use. *)
let functions n =
  String.concat ""
    (List.init n (fun i ->
         Printf.sprintf "function f%d(a) {\n  let x = a + %d;\n  if (x > 2) { return [x, \"s\" + x]; }\n  for (let k = 0; k < 2; k++) { x = x * k; }\n  return { k: x, f: () => x };\n}\nconsole.log(f%d(1).k);\n" i i i))

(* The js-vm probes (checks/linear_time/*.js): the program's text with
   __N__ as [n], run as js_vm.exe runs it, its output dropped; it must exit
   0, so a refusal is not measured. *)
let js_run text () =
  match Vm_commands.js_vm_main ~out:ignore [ text ] with
  | 0 -> ()
  | code -> failwith (Printf.sprintf "growth_counted: the program exited %d" code)

let with_n source n =
  let marker = "__N__" in
  let parts = ref [] and start = ref 0 and i = ref 0 in
  while !i <= String.length source - String.length marker do
    if String.sub source !i (String.length marker) = marker then begin
      parts := String.sub source !start (!i - !start) :: !parts;
      parts := string_of_int n :: !parts;
      i := !i + String.length marker;
      start := !i
    end
    else incr i
  done;
  if !start = 0 then failwith "growth_counted: the probe holds no __N__";
  String.concat "" (List.rev (String.sub source !start (String.length source - !start) :: !parts))

(* [spec]'s workload, its input built now: a step to run just before
   counting (uncounted) and the work counted. *)
let prepared spec =
  let kind, n =
    match String.rindex_opt spec ':' with
    | Some at -> (String.sub spec 0 at, int_of_string (String.sub spec (at + 1) (String.length spec - at - 1)))
    | None -> failwith ("growth_counted: " ^ spec ^ " is not <probe>:<n>; " ^ probes)
  in
  let nothing () = () in
  match kind with
  | "claims" ->
    let reader = match Kava_reader.read ~file:"t.kava" (claimed n) with Ok facts -> facts | Error refusal -> failwith ("refused: " ^ refusal.why) in
    (nothing, fun () -> ignore (Rules_on_reader.claims_measured reader : (unit, Refusal.t) result))
  | "resolved" ->
    let text = functions n in
    (nothing, fun () -> ignore (Ast_lines.resolved_lines text))
  | "typed" ->
    let text = expects ~typed:true n in
    (nothing, fun () -> match Kava_program.typed ~file:"t.kava" text with Ok _ -> () | Error _ -> ())
  | other when String.length other > 7 && String.sub other 0 7 = "reader:" ->
    (* Kava's reader alone, Kava_reader.read, on a shape's program. *)
    let text = shape_of (String.sub other 7 (String.length other - 7)) n in
    (nothing, fun () -> match Kava_reader.read ~file:"t.kava" text with Ok _ -> () | Error (refusal : Refusal.t) -> failwith ("growth_counted: kava refused: " ^ refusal.why))
  | "return_chain" ->
    let text = return_chain n in
    (nothing, fun () -> match Kava_program.typed ~file:"t.kava" text with Ok _ -> () | Error (refusal : Refusal.t) -> failwith ("growth_counted: kava refused the return chain: " ^ refusal.why))
  | other -> (
    match String.split_on_char ':' other with
    | [ "escapes"; shape ] ->
      let read, facts = analysed (shape_of shape n) in
      let open Lowering_facts in
      let open Wasm_lowering in
      ( nothing,
        fun () ->
          let e = Escapes.of_program read facts ~answers:(Value_records.escapes_answers (Value_records.of_program read facts)) in
          ignore (Liveness.of_program read facts e);
          ignore (Pass_reset.proved_loops read facts e (Scalar_sites.of_program read facts e)) )
    | [ "refusals"; shape ] ->
      let read, facts = analysed (shape_of shape n) in
      let open Wasm_lowering in
      let open Lowering_facts in
      (* From an empty memo, as one compile runs it. *)
      ((fun () -> Program_facts.Node_table.reset facts.kinds), fun () -> ignore (Lower_refusals.check facts read.compilers_tree read.program_traps))
    | [ "planner"; shape ] ->
      (* The inliner's planner alone, Inlining.decided by x86's limits and
         memory facts (its call graph, sites, sizes and both plans), on
         the lowering's facts as Program_executable.limited builds them,
         uncounted. The x86 probes can't hold it: with the inliner on, a
         chain's copies grow by design until the depth budget is full, and
         past it the lowering costs over compiler_growth's CPU budget. *)
      let read = Lowering_facts.Comparators.lifted (read_of (shape_of shape n)) in
      let facts = Lowering_facts.Program_facts.of_read ~exports:[] ~keep:[] read in
      let limits = X86_lowering.Program_executable.inlining_limits and memory = X86_lowering.Program_executable.inlining_memory facts in
      (nothing, fun () -> ignore (Lowering_facts.Inlining.decided facts read.compilers_tree ~limits ~memory : Lowering_facts.Inlining.t))
    | [ "wasm"; shape ] ->
      (* The wasm backend whole, from kava's read to the module's bytes:
         Program_module.module_of_read (the lowering's facts, refusals,
         analyses, Lower, the runtime, Outlining, the module's assembly)
         and Encode. *)
      let read = read_of (shape_of shape n) in
      ( nothing,
        fun () ->
          match Wasm_lowering.Program_module.module_of_read ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Wasm_backend.Strings_runtime.Listing read with
          | Ok (m, _, _) -> ignore (Wasm_backend.Encode.module_bytes m : string)
          | Error refusal -> failwith ("growth_counted: the wasm lowering refused: " ^ refusal.what) )
    | [ (("x86" | "x86-uninlined") as backend); shape ] ->
      (* The x86 backend whole, from kava's read to the executable's bytes:
         Program_executable.limited (the facts, the inliner's plan, Walk,
         Select, Allocate, the assembly and the ELF), by x86's inliner
         limits, or with the inliner off (x86-uninlined: the backend below
         the depth the inliner fills by design). *)
      let read = read_of (shape_of shape n) in
      let limits = if backend = "x86" then X86_lowering.Program_executable.inlining_limits else X86_lowering.Program_executable.inliner_off in
      ( nothing,
        fun () ->
          match X86_lowering.Program_executable.limited ~limits ~file:"plant.kava" read with
          | Compiled _ -> ()
          | Kava_refused why -> failwith ("growth_counted: kava refused: " ^ why)
          | Lowering_refused refusal -> failwith ("growth_counted: the x86 lowering refused: " ^ refusal.what) )
    | [ "js"; path ] ->
      let source = In_channel.with_open_bin path In_channel.input_all in
      (nothing, js_run (with_n source n))
    | _ -> failwith ("growth_counted: no probe " ^ other ^ "; " ^ probes))

(* Whether [spec]'s input is cheap to build instrumented: a JavaScript
   probe's is its text. *)
let is_js spec = String.length spec > 3 && String.sub spec 0 3 = "js:"

(* Compacted, not only collected, before each count: a full major
   collection leaves the heap (its size, its free blocks) as the probes
   before it grew it, and allocating from it, and the collector's pace
   over it, moved a count with the probes before it (x86:integer_body
   read 339 after the gate's probes and -261.6 alone, at N = 50; q246). *)
let[@inline never] counted ~keep label (before, work) =
  before ();
  Gc.compact ();
  print_endline ("counting " ^ label);
  counting_start ();
  work ();
  counting_stop label keep

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] -> failwith ("growth_counted: give probes as <probe>:<n>; " ^ probes)
  | specs ->
    (* Every spec is checked before any counting. *)
    List.iter (fun spec -> if not (String.contains spec ':') then failwith ("growth_counted: " ^ spec ^ " is not <probe>:<n>; " ^ probes)) specs;
    (* The VM's first run sets up what every run shares; done here,
       uncounted, it is counted against no probe. *)
    js_run "console.log(1);" ();
    (* Each input built just before its count and dropped after it, so the
       heap a count's collections walk holds that input alone. *)
    let rec each = function
      | [] -> ()
      | spec :: rest ->
        let keep = match rest with next :: _ -> is_js next | [] -> false in
        counted ~keep spec (prepared spec);
        each rest
    in
    each specs
