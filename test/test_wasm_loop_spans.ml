(* Loop_spans (wasm/lowering/loop_spans.ml): each verdict beside its near
   miss, held exactly, by the loops of a plant's tree; then the census of a
   versioned loop, whose proved traps stay Checked (the checked copy writes
   them). The runs (a break and a continue inside a fast copy, a span past
   an array trapping at the same item, two bindings naming one array) are
   oracles/wasm/extra's loop-spans plants. Its line:
   `WASM LOOP SPANS: N of N cases`. *)

open Middle
open Wasm_lowering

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
  match Program_module.analysed ~file:"plant.kava" ~exports:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, _) ->
      let found = ref [] in
      Tree_nodes.iter
        (function
          | Tree_nodes.A_statement ((Ast.While _ | Ast.For _) as s) ->
              let verdict =
                match Loop_spans.of_loop facts s with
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
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* Identity by node: [text]'s first for loop, with a twin of its first read
   a[i] added to its body, the twin at the read's very offset but reading b
   (as a future desugaring could build it). Each proved access's array as
   Lower's table (keyed physically) gives it back: "read a, twin b" when
   the two are kept apart. *)
let twin_reads text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] text with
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
      (match Loop_spans.of_loop facts (Ast.For { loop with body }) with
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

let () =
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
  Printf.printf "WASM LOOP SPANS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
