(* Loop_spans (lowering_facts/loop_spans.ml): each verdict beside its near
   miss, held exactly, by the loops of a plant's tree; then the census of a
   versioned loop, whose proved traps stay Checked (the checked copy writes
   them). The runs (a break and a continue inside a fast copy, a span past
   an array trapping at the same item, two bindings naming one array) are
   oracles/wasm/extra's loop-spans plants. Its line:
   `LOWERING FACTS LOOP SPANS: N of N cases`. *)

open Middle
open Wasm_lowering
open Lowering_facts

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* Each loop's verdict in [text], sorted, joined by "; ". *)
let verdicts text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, _) ->
      let found = ref [] in
      Tree_nodes.iter
        (function
          | Tree_nodes.A_statement ((Ast.While _ | Ast.For _) as s) ->
              let verdict =
                match Loop_spans.of_loop ~lays_out:(fun _ -> true) facts s with
                | None -> "kept"
                | Some plan -> Printf.sprintf "versioned: %d arrays, %d accesses" (List.length plan.arrays) (List.length plan.accesses)
              in
              found := verdict :: !found
          | _ -> ())
        read.compilers_tree.statements;
      String.concat "; " (List.sort compare !found)

(* A function f(a, b) holding [body], called once on two arrays. *)
let plant body =
  "function f(a: i64[], b: i64[]): i64 {\n" ^ body ^ "\n}\nfunction main(): void { console.log(f([1, 2, 3], [4, 5, 6, 7])); }\nmain();"

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* Identity by node: [text]'s first for loop, with a twin of its first read
   a[i] added to its body, the twin at the read's very offset but reading b
   (as a future desugaring could build it). Each proved access's array as
   Lower's table (keyed physically) gives it back: "read a, twin b" when
   the two are kept apart. *)
let twin_reads text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, _) ->
      let first pick =
        let found = ref None in
        Tree_nodes.iter (fun node -> if !found = None then found := pick node) read.compilers_tree.statements;
        Option.get !found
      in
      let loop = first (function Tree_nodes.A_statement (Ast.For loop) -> Some loop | _ -> None) in
      let a_read = first (function Tree_nodes.An_expression (Ast.Index { receiver = Ast.Name ("a", _, _); _ } as e) -> Some e | _ -> None) in
      let b_name = first (function Tree_nodes.An_expression (Ast.Name ("b", _, _) as e) -> Some e | _ -> None) in
      let twin = match a_read with Ast.Index r -> Ast.Index { r with receiver = b_name } | _ -> a_read in
      let body = Ast.Block_statement { statements = [ loop.body; Ast.Expression twin ]; scope = None; captures = false } in
      (match Loop_spans.of_loop ~lays_out:(fun _ -> true) facts (Ast.For { loop with body }) with
       | None -> "kept"
       | Some plan ->
           let table = Program_facts.Node_table.create 4 in
           List.iter (fun (access, a) -> Program_facts.Node_table.replace table access a) plan.accesses;
           let binding_of (e : Ast.expression) = match e with Ast.Name (_, Ast.Local { binding; _ }, _) -> Some binding | _ -> None in
           let a_array = match a_read with Ast.Index r -> binding_of r.receiver | _ -> None in
           let named e =
             match Program_facts.Node_table.find_opt table e with
             | Some array when Some array = a_array -> "a"
             | Some array when Some array = binding_of b_name -> "b"
             | Some _ -> "another"
             | None -> "unproved"
           in
           "read " ^ named a_read ^ ", twin " ^ named twin)

(* Through Lower itself: f's trap checks (calls of the trap routine) when
   its first for loop is lowered, with [twin] a read b[0] whose Index node
   sits at a[i]'s very offset (as a future desugaring could build it) added
   to the loop's body. Loop_spans proves a[i], not b[0] (its key is no
   index), so the twin must be checked in both copies: a proved table keyed
   by offset would take it for a[i] and read it unchecked in the fast copy.
   The census is held in copying mode, so the twin may meet a[i]'s trap
   again (a real program's census would stop on that, a trap met twice). *)
let lowered_checks text ~twin =
  match Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let statements = read.compilers_tree.statements in
      let first pick =
        let found = ref None in
        Tree_nodes.iter (fun node -> if !found = None then found := pick node) statements;
        Option.get !found
      in
      let a_read = first (function Tree_nodes.An_expression (Ast.Index { receiver = Ast.Name ("a", _, _); _ } as e) -> Some e | _ -> None) in
      let b_read = first (function Tree_nodes.An_expression (Ast.Index { receiver = Ast.Name ("b", _, _); _ } as e) -> Some e | _ -> None) in
      let twin_read = match a_read, b_read with Ast.Index a, Ast.Index b -> Ast.Index { b with position = a.position } | _ -> b_read in
      let with_twin (s : Ast.statement) =
        match s with
        | Ast.For loop when twin -> Ast.For { loop with body = Ast.Block_statement { statements = [ loop.body; Ast.Expression twin_read ]; scope = None; captures = false } }
        | _ -> s
      in
      let order, f =
        let rec find order = function
          | [] -> invalid_arg "no function f"
          | (f : Program_facts.top_function) :: rest -> if f.definition.name = "f" then (order, f) else find (order + 1) rest
        in
        find 0 facts.function_order
      in
      let f = { f with definition = { f.definition with statements = List.map with_twin f.definition.statements } } in
      let inlining = Wasm_inlining.decided facts read.compilers_tree ~values:Value_records.none ~frees:None ~owner_functions:[] in
      let arrays = Constant_arrays.of_program facts (Inlining.call_graph inlining) statements in
      let ranges = Range_facts.of_program facts ~arrays statements in
      let products = Small_products.of_statements ranges statements in
      let census = Trap_census.census_of_traps ~messages:(Trap_texts.messages ~file:"plant.kava" read.typed.ruled.owned.reader.tokens) ~products ~ranges read.program_traps in
      let unrolled = Unrolled_loops.of_program ~arrays ~inlining ~frees:None statements in
      let shared = Lower.shared_of_facts facts ~census ~frees:None ~inlining ~unrolled ~values:Value_records.none ~wrapped:Wrapped_remainders.none ~trapped_appends:[] in
      Trap_census.copy_entered census;
      let lowered = Lower.top_function shared ~order f in
      let trap_routine = shared.runtime_first + Lower.own_routine Wasm_backend.Runtime.trap_routine in
      let calls = Array.fold_left (fun n (i : Wasm_backend.Wasm_instr.t) -> match i with Call index when (index :> int) = trap_routine -> n + 1 | _ -> n) 0 lowered.body in
      string_of_int calls

let () =
  (let plain = "let t: i64 = 0;\nfor (let i: i64 = 0; i < a.length; i++) { t = t + a[i]; }\nreturn t + b[0];" in
   match int_of_string_opt (lowered_checks (plant plain) ~twin:false), int_of_string_opt (lowered_checks (plant plain) ~twin:true) with
   | Some without, Some with_twin ->
       check "identity through Lower: a twin b[0] at a[i]'s offset is checked in both copies (two more checks)" (string_of_int (with_twin - without)) "2"
   | _ -> check "identity through Lower: lowered" (lowered_checks (plant plain) ~twin:true) "a count");
  check "identity: a twin read at one offset over another array is kept apart"
    (twin_reads (plant "let t: i64 = 0;\nfor (let i: i64 = 0; i < a.length; i++) { t = t + a[i] + b[0]; }\nreturn t;")) "read a, twin b";
  check "fib's shape: a while, its step last, reads of a and b, a store into a"
    (verdicts (plant "const n: i64 = a.length; let i: i64 = 0;\nwhile (i < n) { const s: i64 = a[i] + b[i]; a[i] = s; i = i + 1; }\nreturn a[0];"))
    "versioned: 2 arrays, 3 accesses";
  check "near miss: a statement after the step (it could read past the span)"
    (verdicts (plant "const n: i64 = a.length; let i: i64 = 0; let t: i64 = 0;\nwhile (i < n) { t = t + a[i]; i = i + 1; t = t + 1; }\nreturn t;"))
    "kept";
  check "a for loop with i++, its limit an array's length"
    (verdicts (plant "for (let i: i64 = 0; i < a.length; i++) { a[i] = a[i] + b[i]; }\nreturn a[0];"))
    "versioned: 2 arrays, 3 accesses";
  check "near miss: a call in the body (it could push)"
    (verdicts (plant "for (let i: i64 = 0; i < a.length; i++) { a[i] = a[i] + 1; console.log(i); }\nreturn a[0];"))
    "kept";
  check "near miss: a push in the body"
    (verdicts (plant "for (let i: i64 = 0; i < 2; i++) { b.push(a[i]); }\nreturn b[0];"))
    "kept";
  check "near miss: a store at another index (it could append)"
    (verdicts (plant "for (let i: i64 = 0; i < 2; i++) { a[i + 1] = a[i]; }\nreturn a[0];"))
    "kept";
  check "a read at another index stays checked; a[i] is proved"
    (verdicts (plant "let t: i64 = 0;\nfor (let i: i64 = 0; i < 2; i++) { t = t + a[i] + a[i + 1]; }\nreturn t;"))
    "versioned: 1 arrays, 1 accesses";
  check "near miss: the index stepped again in the body"
    (verdicts (plant "let t: i64 = 0;\nfor (let i: i64 = 0; i < a.length; i++) { t = t + a[i]; i += 1; }\nreturn t;"))
    "kept";
  check "near miss: the limit written in the loop"
    (verdicts (plant "let n: i64 = a.length; let t: i64 = 0;\nfor (let i: i64 = 0; i < n; i++) { t = t + a[i]; n = n - 1; }\nreturn t;"))
    "kept";
  check "near miss: the array a store names written in the loop"
    (verdicts (plant "let c: i64[] = a;\nfor (let i: i64 = 0; i < 2; i++) { c[i] = 9; c = b; }\nreturn a[0];"))
    "kept";
  check "nested loops: the inner is versioned, the outer (it holds a loop) is kept"
    (verdicts (plant "let t: i64 = 0;\nfor (let j: i64 = 0; j < 2; j++) { for (let i: i64 = 0; i < a.length; i++) { t = t + a[i]; } }\nreturn t;"))
    "kept; versioned: 1 arrays, 1 accesses";
  check "two bindings naming one array: both proved, each tested"
    (verdicts (plant "const c: i64[] = a;\nfor (let i: i64 = 0; i < a.length; i++) { a[i] = c[i] + 1; }\nreturn a[0];"))
    "versioned: 2 arrays, 2 accesses";
  check "a break and a continue inside: still versioned"
    (verdicts (plant "let t: i64 = 0;\nfor (let i: i64 = 0; i < a.length; i++) { if (a[i] === 2) continue; if (a[i] > 2) break; t = t + a[i]; }\nreturn t;"))
    "versioned: 1 arrays, 3 accesses";
  check "a versioned loop's traps: each written once, by the checked copy (the step i++ elided, Range_facts: i < a.length bounds it)"
    (census (plant "for (let i: i64 = 0; i < a.length; i++) { a[i] = a[i] + b[i]; }\nreturn a[0];"))
    "6 traps, 5 checked, 0 kept, 1 elided";
  Printf.printf "LOWERING FACTS LOOP SPANS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
