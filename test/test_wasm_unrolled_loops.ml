(* Unrolled_loops (wasm/lowering/unrolled_loops.ml) and Constant_arrays
   (wasm/lowering/constant_arrays.ml), the nibble lane's B: each for-of's
   decision, unrolled with its count of items or kept, each rule beside its
   near miss, held exactly; then the census of an unrolled plant. The runs
   (output, traps at the right copy) are oracles/wasm/extra's unroll
   plants. Last, identity by node: trees built with two name nodes at one
   offset, each counted (Local_writes, Constant_arrays, Call_graph,
   Unrolled_loops). Its line: `WASM UNROLLED LOOPS: N of N cases`. *)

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

(* Each for-of of [text], in the order Tree_nodes meets it: "N items" when
   it is unrolled, "kept" when not; joined by "; ", or what stopped it. *)
let decided ?(exports = []) text =
  match Program_module.analysed ~file:"plant.kava" ~exports ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let statements = read.compilers_tree.statements in
      let owned = Owned_frees.of_program read facts escapes in
      let scalars = Scalar_sites.of_program ~is_owner:(Owned_frees.is_owner owned) read facts escapes in
      let passes = Pass_reset.proved_loops read facts escapes scalars in
      let liveness = Liveness.of_program read facts escapes in
      let exported : bool = exports <> [] in
      let inlining =
        Wasm_inlining.decided facts read.compilers_tree ~values:(if exported then Value_records.none else Value_records.of_program read facts)
          ~frees:(if exported then None else Some (escapes, passes, scalars))
          ~owner_functions:(if exported then [] else Owned_frees.owner_functions owned)
      in
      let arrays = Constant_arrays.of_program facts (Inlining.call_graph inlining) statements in
      let t = Unrolled_loops.of_program ~arrays ~inlining ~frees:(if exported then None else Some (escapes, liveness, passes, scalars)) statements in
      let found = ref [] in
      Middle.Tree_nodes.iter
        (function
          | Middle.Tree_nodes.A_statement (Ast.For_of _ as s) ->
              found := (match Unrolled_loops.plan t s with Some p -> Printf.sprintf "%d items" (List.length p.items) | None -> "kept") :: !found
          | _ -> ())
        statements;
      String.concat "; " (List.rev !found)

(* Whether Call_graph says top-level function [name] of [text] is only
   called directly, read past the lowering's refusals (as Range_facts'
   tests read), so a form the lowering refuses today is held here too. *)
let direct text name =
  match Middle.Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Middle.Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let graph = Call_graph.of_program facts read.compilers_tree in
      let found = ref "no such function" in
      Program_facts.Binding_table.iter
        (fun binding (_, (f : Program_facts.top_function)) ->
          if f.definition.name = name then found := (if Call_graph.directly_called graph binding <> None then "direct" else "not direct"))
        facts.functions;
      !found

(* Constant_arrays' items for the local [name] of [text] ("N items" or
   "none"), read past the lowering's refusals, so a naming the lowering
   refuses today (a spread, a pattern, printing) is held here too. *)
let array_items text name =
  match Middle.Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Middle.Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let arrays = Constant_arrays.of_program facts (Call_graph.of_program facts read.compilers_tree) read.compilers_tree.statements in
      let found = ref "no such local" in
      Middle.Tree_nodes.iter
        (function
          | Middle.Tree_nodes.A_pattern (Ast.Leaf (Ast.To_name (n, Ast.Local { binding; _ }, _))) when n = name ->
              found := (match Constant_arrays.items arrays binding with Some items -> Printf.sprintf "%d items" (List.length items) | None -> "none")
          | _ -> ())
        read.compilers_tree.statements;
      !found

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* A main holding [body] after `const ps: i64[] = ITEMS;` and `let t`,
   printing t; [before] goes above it. *)
let plant ?(before = "") ?(items = "[1, 2, 3]") body =
  before ^ "function main(): void {\nconst ps: i64[] = " ^ items ^ ";\nlet t: i64 = 0;\n" ^ body ^ "\nconsole.log(t);\n}\nmain();"

let sum = "for (const p of ps) t = t + p;"

let () =
  (* The array's life (Constant_arrays): every naming by its parent. An
     item's step or compound store (`ps[0]++`, `ps[1] += 2`), a closure
     (a capture) and a function taken as a value are refused before the
     lowering (kava's typing, Lower_refusals), so no case here reaches them;
     Constant_arrays drops each all the same (its header). *)
  check "a local literal only walked: unrolled" (decided (plant sum)) "3 items";
  check "read by item and length too: unrolled" (decided (plant (sum ^ " t = t + ps[0] + ps.length;"))) "3 items";
  check "near miss: pushed later" (decided (plant (sum ^ " ps.push(4);"))) "kept";
  check "near miss: an item stored" (decided (plant (sum ^ " ps[0] = 5;"))) "kept";
  check "near miss: aliased" (decided (plant (sum ^ " const qs: i64[] = ps; t = t + qs[0];"))) "kept";
  check "near miss: held in a record's field" (decided (plant (sum ^ " const r: { a: i64[] } = { a: ps }; t = t + r.a[0];"))) "kept";
  check "near miss: one item a negated literal (no fact)" (decided (plant ~items:"[1, 2, -3]" sum)) "kept";
  (* Through parameters (Call_graph.directly_called). *)
  let walker = "function w(xs: i64[]): i64 { let s: i64 = 0; for (const x of xs) s = s + x; return s; }\n" in
  check "passed to a function only called directly: unrolled there" (decided (plant ~before:walker "t = w(ps);")) "3 items";
  check "two callers passing equal items: unrolled"
    (decided (plant ~before:walker "const qs: i64[] = [1, 2, 3];\nt = w(ps) + w(qs);")) "3 items";
  check "near miss: two callers passing different items"
    (decided (plant ~before:walker "const qs: i64[] = [1, 2, 4];\nt = w(ps) + w(qs);")) "kept";
  check "near miss: one caller passing a literal, no name"
    (decided (plant ~before:walker "t = w(ps) + w([1, 2, 3]);")) "kept";
  check "near miss: the callee stores into it (an inout loan)"
    (decided (plant ~before:"function s(inout xs: i64[]): void { xs[0] = 9; }\n" (sum ^ " s(inout ps);"))) "kept";
  check "a recursive caller with a root: unrolled"
    (decided (plant ~before:"function r(xs: i64[], n: i64): i64 { let s: i64 = 0; for (const x of xs) s = s + x; return n === 0 ? s : r(xs, n - 1); }\n" "t = r(ps, 2);"))
    "3 items";
  check "near miss: a parameter only its own cycle passes"
    (decided "function r(xs: i64[], n: i64): i64 { let s: i64 = 0; for (const x of xs) s = s + x; return n === 0 ? s : r(xs, n - 1); }\nconsole.log(1);")
    "kept";
  (* The loop's own shape. *)
  check "near miss: a break" (decided (plant "for (const p of ps) { if (p > 1) break; t = t + p; }")) "kept";
  check "near miss: a continue" (decided (plant "for (const p of ps) { if (p > 1) continue; t = t + p; }")) "kept";
  check "near miss: labelled" (decided (plant "outer: for (const p of ps) t = t + p;")) "kept";
  check "near miss: an empty array" (decided (plant ~items:"[]" sum)) "kept";
  check "8 items: unrolled" (decided (plant ~items:"[1, 2, 3, 4, 5, 6, 7, 8]" sum)) "8 items";
  check "near miss: 9 items" (decided (plant ~items:"[1, 2, 3, 4, 5, 6, 7, 8, 9]" sum)) "kept";
  check "near miss: a body that allocates (an Escapes site)"
    (decided (plant "let s: string = \"\";\nfor (const p of ps) { s = s + \"x\"; t = t + s.length + p; }")) "kept";
  check "the same without the string: unrolled"
    (decided (plant "for (const p of ps) { t = t + 1 + p; }")) "3 items";
  let big = String.concat " " (List.init 12 (fun _ -> "t = t + p * p - p;")) in
  check "near miss: 8 copies past the node bound" (decided (plant ~items:"[1, 2, 3, 4, 5, 6, 7, 8]" ("for (const p of ps) { " ^ big ^ " }"))) "kept";
  check "the same body, 3 copies: under the bound" (decided (plant ("for (const p of ps) { " ^ big ^ " }"))) "3 items";
  check "nested, 3 by 3: both unrolled"
    (decided (plant "for (const p of ps) { for (const q of ps) t = t + p * q; }")) "3 items; 3 items";
  check "near miss: nested 8 by 8 past the bound: the inner one alone"
    (decided (plant ~items:"[1, 2, 3, 4, 5, 6, 7, 8]" "for (const p of ps) { for (const q of ps) t = t + p * q + p - q; }")) "kept; 8 items";
  (* The census: each trap once, whatever the copies. *)
  check "an unrolled body's traps: one each, as the loop's"
    (census (plant "for (const p of ps) t = t + divTrunc(100, p) + p;"))
    (census (plant ~items:"[1, 2, 3, 4, 5, 6, 7, 8, 9]" "for (const p of ps) t = t + divTrunc(100, p) + p;"));
  (* The unroll plant's loops: each one its header says is unrolled is. *)
  check "test_programs/wasm/plants/unroll-items.kava, each for-of in Tree_nodes' order"
    (decided (In_channel.with_open_bin "../test_programs/wasm/plants/unroll-items.kava" In_channel.input_all))
    "kept; kept; kept; kept; kept; 3 items; 3 items; 3 items; 3 items; 6 items; 6 items";
  (* Call_graph's rule, read before the lowering's refusals. *)
  check "a function only called: direct" (direct "function tick(): void { console.log(1); }\ntick();" "tick") "direct";
  check "near miss: a function named as a value"
    (direct "function tick(): void { console.log(1); }\nconst h = tick;\nh();\ntick();" "tick") "not direct";
  let walker32 = "function w(xs: i32[]): i32 { let s: i32 = 0; for (const x of xs) s = s + x; return s; }\n" in
  let main32 = walker32 ^ "function main(): void { const ps: i32[] = [1, 2, 3]; console.log(w(ps)); }\nmain();" in
  check "an i32[] walked in a function only called: unrolled" (decided main32) "3 items";
  check "near miss: the same function exported (a page passes what it likes)" (decided ~exports:[ "w" ] main32) "kept";
  check "near miss: returned"
    (decided "function mk(): i64[] { const ps: i64[] = [1, 2, 3]; let t: i64 = 0; for (const p of ps) t = t + p; console.log(t); return ps; }\nfunction main(): void { const qs: i64[] = mk(); console.log(qs.length); }\nmain();")
    "kept";
  (* Namings the lowering refuses today, held at Constant_arrays itself. An
     i64[]'s `length` written is refused by kava's typing ("make a new
     array"), so it can't be planted. *)
  check "the plain plant's array: 3 items" (array_items (plant sum) "ps") "3 items";
  check "near miss: spread into another array" (array_items (plant (sum ^ " const qs: i64[] = [...ps]; t = t + qs.length;")) "ps") "none";
  check "near miss: taken apart by a pattern" (array_items (plant (sum ^ " const [a] = ps; t = t + 1;")) "ps") "none";
  check "near miss: printed" (array_items (plant (sum ^ " console.log(ps);")) "ps") "none"
(* Identity by node, never by offset alone: trees built here as a future
   desugaring would build them, two name nodes at one offset, each counted
   (Local_writes, Constant_arrays, Call_graph, Unrolled_loops). *)
let at offset : Lexer.source_position = { line = 1; column = 1; offset; origin = Written }

let no_span : Ast.span = { start_offset = 0; end_offset = 0 }

(* Local_writes' writes of the one local [x] of a tree it builds, `[x] = a;`
   after `let x;` in Tree_nodes' order (it meets the last statement first),
   with the destructuring's leaf at [offset] (0 is the declarator's). *)
let writes_of_x offset =
  let x = Binding.nth Binding.first 0 and a = Binding.nth Binding.first 1 in
  let named b o = Ast.To_name ("x", Ast.Local { hops = 0; index = Binding.to_int b; binding = b }, at o) in
  let statements =
    [ Ast.Expression (Destructure (Array_pattern ([ Item { pattern = Leaf (named x offset); default = None } ], None), Name ("a", Local { hops = 0; index = 1; binding = a }, at 9), at offset));
      Ast.Declare (Let, [ { pattern = Leaf (named x 0); init = None; position = at 0 } ]) ]
  in
  let found = ref [] in
  Middle.Local_writes.iter
    (fun b write -> if Binding.compare b x = 0 then found := (match write with Middle.Local_writes.Declared _ -> "declared" | Assigned _ -> "assigned" | Stepped _ -> "stepped" | Bound -> "bound") :: !found)
    statements;
  String.concat ", " (List.rev !found)

(* The read plant of [text], and the first node [pick] finds in it. *)
let first_found text pick =
  match Middle.Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Middle.Refusal.t) -> failwith ("kava refused: " ^ refusal.why)
  | Ok read ->
      let found = ref None in
      Middle.Tree_nodes.iter (fun node -> if !found = None then found := pick node) read.compilers_tree.statements;
      (match !found with Some node -> (read, node) | None -> failwith "no such node")

(* The plain plant's for-of over ps, read. *)
let plant_loop text =
  first_found text (function Middle.Tree_nodes.A_statement (Ast.For_of loop) -> Some loop | _ -> None)

(* Constant_arrays' items for ps in the plant [text], with [extra] built
   from its for-of (ps's naming at the for-of's iterable) added to the
   program's statements. *)
let items_with text extra =
  let read, loop = plant_loop text in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
  let statements = read.compilers_tree.statements @ extra loop in
  let arrays = Constant_arrays.of_program facts (Call_graph.of_program facts read.compilers_tree) statements in
  match loop.iterable with
  | Ast.Name (_, Local { binding; _ }, _) -> (match Constant_arrays.items arrays binding with Some items -> Printf.sprintf "%d items" (List.length items) | None -> "none")
  | _ -> "no name"

(* ps named again, at its iterable's very offset, as [parent] gives it. *)
let renamed parent (loop : Ast.for_of_loop) = [ Ast.Expression (parent loop.iterable) ]

let pushed receiver = Ast.Call { callee = Member { receiver; key = "push"; position = at 0; span = no_span }; arguments = []; position = at 0; span = no_span }
let length_of receiver = Ast.Member { receiver; key = "length"; position = at 0; span = no_span }

(* Unrolled_loops' plan of ps's for-of and of its twin: one at its offset
   walking ps too, but by the name qs. *)
let twin_plans text =
  let read, loop = plant_loop text in
  let _, qs = first_found text (function Middle.Tree_nodes.A_pattern (Ast.Leaf (Ast.To_name ("qs", slot, _))) -> Some slot | _ -> None) in
  let twin = Ast.For_of { loop with pattern = Leaf (To_name ("qs", qs, (match loop.pattern with Leaf (To_name (_, _, p)) -> p | _ -> at 0))) } in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
  let statements = read.compilers_tree.statements @ [ twin ] in
  let inlining = Wasm_inlining.decided facts read.compilers_tree ~values:Value_records.none ~frees:None ~owner_functions:[] in
  let arrays = Constant_arrays.of_program facts (Inlining.call_graph inlining) statements in
  let t = Unrolled_loops.of_program ~arrays ~inlining ~frees:None statements in
  let said s = match Unrolled_loops.plan t s with Some p -> Printf.sprintf "%d items" (List.length p.items) | None -> "kept" in
  said (Ast.For_of loop) ^ "; " ^ said twin

(* Call_graph's word on tick, with [extra] built from tick's call's callee
   added to the program. *)
let direct_with extra =
  let read, callee = first_found "function tick(): void { console.log(1); }\ntick();" (function Middle.Tree_nodes.An_expression (Ast.Call { callee = Ast.Name ("tick", _, _) as c; _ }) -> Some c | _ -> None) in
  let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
  let program = { read.compilers_tree with statements = read.compilers_tree.statements @ extra callee } in
  let graph = Call_graph.of_program facts program in
  let found = ref "no such function" in
  Program_facts.Binding_table.iter
    (fun binding (_, (f : Program_facts.top_function)) -> if f.definition.name = "tick" then found := (if Call_graph.directly_called graph binding <> None then "direct" else "not direct"))
    facts.functions;
  !found

let () =
  check "Local_writes: a destructuring's x at the declarator's own offset is still a write" (writes_of_x 0) "declared, bound";
  check "near miss: the same at its own offset" (writes_of_x 5) "declared, bound";
  check "Constant_arrays: ps pushed at its for-of's naming's offset drops it" (items_with (plant sum) (renamed pushed)) "none";
  check "near miss: its length read there keeps it" (items_with (plant sum) (renamed length_of)) "3 items";
  check "near miss: nothing added" (items_with (plant sum) (fun _ -> [])) "3 items";
  check "Constant_arrays: ps read inside a function nested in main (a capture) drops it"
    (array_items (plant (sum ^ " function g(): i64 { return ps[0]; } t = t + g();")) "ps") "none";
  check "near miss: the same read in main itself" (array_items (plant (sum ^ " t = t + ps[0];")) "ps") "3 items";
  check "Constant_arrays: allowed namings nested in allowed parents, each counted once"
    (array_items (plant (sum ^ " t = t + ps[ps[ps.length - 3]];")) "ps") "3 items";
  let with_qs = plant (sum ^ " const qs: i64[] = [4, 5]; qs.push(6); t = t + qs.length;") in
  check "Unrolled_loops: a twin for-of at one offset by another name is kept" (twin_plans with_qs) "3 items; kept";
  check "Call_graph: tick named as a value at its call's offset is not direct" (direct_with (fun callee -> [ Ast.Expression callee ])) "not direct";
  check "near miss: called again there, direct"
    (direct_with (fun callee -> [ Ast.Expression (Call { callee; arguments = []; position = at 0; span = no_span }) ])) "direct"

let () =
  Printf.printf "WASM UNROLLED LOOPS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
