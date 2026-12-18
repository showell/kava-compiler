(* The inliner (lowering_facts/inlining.ml, W9), on wasm's limits and memory answers: each verdict beside
   its near miss, held exactly; then the lowering's copies (below). Its
   line: `LOWERING FACTS INLINING: N of N cases`. *)

open Wasm_backend
open Wasm_lowering
open Lowering_facts

let failures = ref 0
let checks = ref 0

let check_text what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* A plant's verdict lines, joined by "; ", or what stopped it. *)
(* Inlining's decision over an analysed plant, made as Program_module makes
   it: no frees, values or owners in a module with exports. *)
let decided_as_compiled ?(owners = true) (read : Middle.Kava_program.read) facts escapes =
  if Program_facts.is_exported facts then Wasm_inlining.decided facts read.compilers_tree ~values:Value_records.none ~frees:None ~owner_functions:[]
  else
    let owned = Owned_frees.of_program read facts escapes in
    let scalars = Scalar_sites.of_program ~is_owner:(Owned_frees.is_owner owned) read facts escapes in
    Wasm_inlining.decided facts read.compilers_tree ~values:(Value_records.of_program read facts)
      ~frees:(Some (escapes, Pass_reset.proved_loops read facts escapes scalars, scalars))
      ~owner_functions:(if owners then Owned_frees.owner_functions owned else [])

let verdicts ?(exports = []) text =
  match Program_module.analysed ~file:"plant.kava" ~exports ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> String.concat "; " (Inlining.verdict_lines (decided_as_compiled read facts escapes))

let verdict ?exports what text expected = check_text what (verdicts ?exports text) expected

(* A plant's plans (Inlining.plan_lines), joined by "; ", or what stopped it. *)
let plans ?owners text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> String.concat "; " (Inlining.plan_lines (decided_as_compiled ?owners read facts escapes))

let plans_held what text expected = check_text what (plans text) expected

(* Each for-of of a plant, "unrolled" or "kept" (Unrolled_loops, counting
   copies in the Hot plan), joined by "; ". *)
let unrolled text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let inlining = decided_as_compiled read facts escapes in
      let statements = read.compilers_tree.statements in
      let owned = Owned_frees.of_program read facts escapes in
      let scalars = Scalar_sites.of_program ~is_owner:(Owned_frees.is_owner owned) read facts escapes in
      let frees = Some (escapes, Liveness.of_program read facts escapes, Pass_reset.proved_loops read facts escapes scalars, scalars) in
      let arrays = Constant_arrays.of_program facts (Inlining.call_graph inlining) statements in
      let u = Unrolled_loops.of_program ~arrays ~inlining ~frees statements in
      let found = ref [] in
      Middle.Tree_nodes.iter
        (function
          | Middle.Tree_nodes.A_statement (Ast.For_of _ as s) -> found := (if Unrolled_loops.plan u s <> None then "unrolled" else "kept") :: !found
          | _ -> ())
        statements;
      String.concat "; " (List.rev !found)

(* A number function of [terms] additions of its parameter, negated when
   [negated]: 2 terms - 1 nodes for the sum, 1 for the return, 1 for the
   negation. *)
let summed ~terms ~negated =
  let sum = String.concat " + " (List.init terms (fun _ -> "a")) in
  Printf.sprintf "function g(a: number): number { return %s; }\nconsole.log(g(1));" (if negated then "-(" ^ sum ^ ")" else sum)

(* The module of a plant, or what stopped it. *)
let compiled ?(exports = []) text =
  match Program_module.compiled ~file:"plant.kava" ~exports ~keep:[] ~free_body:Listing text with
  | Compiled c -> Ok c
  | Kava_refused why -> Error ("kava refused: " ^ why)
  | Lowering_refused r -> Error r.what

(* How many calls of [callee] [caller]'s code makes, by the codes' names
   (`_start` first, its index just past the imports). *)
let calls ?(exports = []) text ~caller ~callee =
  match compiled ~exports text with
  | Error why -> "stopped: " ^ why
  | Ok c ->
      let first = Module_imports.start_index ~exported:(exports <> []) in
      let named name = List.find_opt (fun (code : Wasm_module.code) -> code.code_name = Some name) c.wasm.codes in
      let index name =
        let rec at i = function
          | [] -> None
          | (code : Wasm_module.code) :: rest -> if code.code_name = Some name then Some (first + i) else at (i + 1) rest
        in
        at 0 c.wasm.codes
      in
      match named caller, index callee with
      | Some code, Some target ->
          let n = Array.fold_left (fun n (i : Wasm_instr.t) -> match i with Call f when (f :> int) = target -> n + 1 | _ -> n) 0 code.body in
          Printf.sprintf "%d calls" n
      | _ -> "no such code"

let calls_held ?exports what text ~caller ~callee expected = check_text what (calls ?exports text ~caller ~callee) expected

(* A plant's census counts, compiled. *)
let census text =
  match compiled text with
  | Error why -> "stopped: " ^ why
  | Ok c -> Printf.sprintf "%d traps, %d checked, %d kept" c.census.traps c.census.checked c.census.kept

(* How many of [owner]'s sites Scalar_sites replaces. *)
let replaced text ~owner =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let scalars = Scalar_sites.of_program read facts escapes in
      let n = ref 0 in
      List.iteri (fun i (s : Escapes.site) -> if s.owner = owner && Scalar_sites.is_replaced_site scalars i then incr n) (Escapes.sites escapes);
      Printf.sprintf "%d replaced" !n

(* The plan of the first call of a top-level function [caller] makes:
   each argument's kind, joined by ", ". *)
let planned text ~caller =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> (
      let t = decided_as_compiled read facts escapes in
      let order, f =
        let rec find order = function
          | [] -> invalid_arg "planned: no such caller"
          | (f : Program_facts.top_function) :: rest -> if f.definition.name = caller then (order, f) else find (order + 1) rest
        in
        find 0 facts.function_order
      in
      let first = ref None in
      Middle.Tree_nodes.iter
        (function
          | Middle.Tree_nodes.An_expression (Ast.Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } as call)
            when !first = None && Program_facts.Binding_table.mem facts.functions binding ->
              first := Some (binding, arguments, call)
          | _ -> ())
        f.definition.statements;
      match !first with
      | None -> "no call"
      | Some (binding, arguments, call) -> (
          match Inlining.plan t ~context:(Inlining.standalone_of_order t order) ~in_start:false ~read_literal:(fun b ->
              Option.map (fun (c : Constant_bindings.constant) -> c.literal)
                (Constant_bindings.constant facts.constant_bindings (Constant_bindings.carried_table ()) b))
              ~call binding arguments with
          | None -> "a call"
          | Some p ->
              String.concat ", "
                (List.map (function Inlining.Fresh -> "fresh" | Aliased _ -> "aliased" | Constant _ -> "constant") p.arguments)))

let read_file path = In_channel.with_open_bin path In_channel.input_all

let () =
  (* Eligibility and each function's two sizes; the sites' decisions are
     the plans' cases below. *)
  verdict "a two-node sum" "function add(a: i64, b: i64): i64 { return a + b; }\nconsole.log(add(1, 2));" "add: inlinable (cold 4, hot 4 nodes)";
  verdict "at the bound" (summed ~terms:38 ~negated:true) "g: inlinable (cold 77, hot 77 nodes)";
  verdict "one node past the bound" (summed ~terms:39 ~negated:false) "g: inlinable (cold 78, hot 78 nodes)";
  (* Recursion: never; a plain callee of a recursive function, and its
     caller with the copy's size counted in, inlined. *)
  verdict "a recursive function beside its plain callee"
    "function fib(n: i64): i64 { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }\nfunction inc(a: i64): i64 { return a + 1; }\nfunction top(n: i64): i64 { return inc(fib(n)); }\nconsole.log(top(5));"
    "fib: recursive (cold 19, hot 19 nodes); inc: inlinable (cold 4, hot 4 nodes); top: inlinable (cold 10, hot 10 nodes)";
  verdict "mutual recursion"
    "function even(n: i64): boolean { if (n === 0) return true; return odd(n - 1); }\nfunction odd(n: i64): boolean { if (n === 0) return false; return even(n - 1); }\nconsole.log(even(4));"
    "even: recursive (cold 13, hot 13 nodes); odd: recursive (cold 13, hot 13 nodes)";
  (* A site the function owns refuses it where the module frees; with
     exports nothing is freed, and the same body is inlined. *)
  verdict "a site, in a module that frees" "function greet(s: string): string { return s + \"!\"; }\nconsole.log(greet(\"a\"));"
    "greet: owns an allocation site (cold 4, hot 4 nodes)";
  verdict ~exports:[ "total" ] "the same site, in a module with exports"
    "function greet(s: string): string { return s + \"!\"; }\nfunction total(): i64 { return greet(\"a\").length; }"
    "greet: inlinable (cold 4, hot 4 nodes); total: inlinable (cold 9, hot 9 nodes)";
  (* A loop Pass_reset proves (its pass calls a function that allocates),
     beside the same loop calling a function that doesn't. *)
  verdict "a proved loop"
    "function mk(i: i64): i64 { const s: string = \"a\" + i; return s.length; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; i++) c = c + mk(i); return c; }\nconsole.log(h(3));"
    "mk: owns an allocation site (cold 7, hot 7 nodes); h: holds a proved loop (cold 18, hot 18 nodes)";
  verdict "a loop no pass of which allocates"
    "function mk(i: i64): i64 { return i + 1; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; i++) c = c + mk(i); return c; }\nconsole.log(h(3));"
    "mk: inlinable (cold 4, hot 4 nodes); h: inlinable (cold 22, hot 22 nodes)";
  (* The size measure after value records: a value record's field read is
     its receiver's one local read, and its literal is its fields, so each
     body measures as its scalar twin; a reference record's beside it
     counts both. *)
  verdict "a value record's field reads: the scalar twin's size"
    "type V = { x: number, y: number };\nfunction g(lent v: V): number { return v.x + v.y; }\nconsole.log(g({ x: 1, y: 2 }));"
    "g: inlinable (cold 4, hot 4 nodes)";
  verdict "the scalar twin" "function g(x: number, y: number): number { return x + y; }\nconsole.log(g(1, 2));" "g: inlinable (cold 4, hot 4 nodes)";
  verdict "near miss: a reference record's field reads count"
    "type W = { x: number, s: string };\nfunction g(lent w: W): number { return w.x + w.x; }\nconsole.log(g({ x: 1, s: \"a\" }));"
    "g: inlinable (cold 6, hot 6 nodes)";
  verdict "a value record's literal: its fields alone"
    "type V = { x: number, y: number };\nfunction mk(a: number): own V { return { x: a, y: a }; }\nown const v: V = mk(2);\nconsole.log(v.x);"
    "mk: inlinable (cold 3, hot 3 nodes)";
  (* Sites (the header's DECISION): a callee past the small tier, copied
     at a hot site and called at a cold one, each beside its near miss. *)
  plans_held "a 78-160 callee: a loop site copies it, a straight site of a Cold body calls it"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { console.log(g(1)); let t: i64 = 0; for (let i: i64 = 0; i < 3; i++) t = t + g(i); console.log(t); }\nmain();" "_start/Cold (lowered): main@3:5 call (size); g/Cold (lowered): ; g/Hot: ; main/Cold (lowered): g@2:102 copy Hot, g@2:38 call (size); main/Hot: g@2:102 copy Hot, g@2:38 call (budget)";
  plans_held "hot through an inlined caller: h's Hot copy holds g's"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction h(a: i64): i64 { return g(a) + 1; }\nfunction main(): void { let t: i64 = 0; for (let i: i64 = 0; i < 3; i++) t = t + h(i); console.log(t); }\nmain();" "_start/Cold (lowered): main@4:5 call (size); g/Cold (lowered): ; g/Hot: ; h/Cold (lowered): g@2:35 call (size); h/Hot: g@2:35 copy Hot; main/Cold (lowered): h@3:83 copy Hot; main/Hot: h@3:83 copy Hot";
  plans_held "hot through a caller called, not copied: k's own body is lowered Hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction k(a: i64): i64 { return g(a) + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; for (let a: i64 = 0; a < 3; a++) t = t + k(a); console.log(t); }\nmain();" "_start/Cold (lowered): main@4:5 copy Cold; g/Cold (lowered): ; g/Hot: ; k/Cold: g@2:35 call (size); k/Hot (lowered): g@2:35 copy Hot; main/Cold (lowered): k@3:83 call (size); main/Hot: k@3:83 call (size)";
  plans_held "near miss: k called once, straight: lowered Cold, g a call"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction k(a: i64): i64 { return g(a) + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { console.log(k(2)); }\nmain();" "_start/Cold (lowered): main@4:5 copy Cold; g/Cold (lowered): ; g/Hot: ; k/Cold (lowered): g@2:35 call (size); k/Hot: g@2:35 copy Hot; main/Cold (lowered): k@3:38 call (size); main/Hot: k@3:38 call (size)";
  plans_held "a recursive function's sites are hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction r(n: i64): i64 { if (n < 1) return 0; return g(n) + r(n - 1); }\nconsole.log(r(3));" "_start/Cold (lowered): r@3:14 call (recursive); g/Cold (lowered): ; g/Hot: ; r/Cold: g@2:56 call (size), r@2:63 call (recursive); r/Hot (lowered): g@2:56 copy Hot, r@2:63 call (recursive)";
  plans_held "the budget: the deeper loop site copies, the shallower then calls (budget)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; for (let i: i64 = 0; i < 3; i++) { t = t + g(i); for (let j: i64 = 0; j < 3; j++) t = t + g(j); } console.log(t); }\nmain();" "_start/Cold (lowered): main@3:5 call (size); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:132 copy Hot, g@2:85 call (budget); main/Hot: g@2:132 copy Hot, g@2:85 call (budget)";
  plans_held "one function's Cold and Hot copies differ: m's straight g"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction m(a: i64): i64 { return g(a) + 1; }\nfunction main(): void { console.log(m(1)); let t: i64 = 0; for (let i: i64 = 0; i < 3; i++) t = t + m(i); console.log(t); }\nmain();" "_start/Cold (lowered): main@4:5 call (size); g/Cold (lowered): ; g/Hot: ; m/Cold (lowered): g@2:35 call (size); m/Hot: g@2:35 copy Hot; main/Cold (lowered): m@3:102 copy Hot, m@3:38 copy Cold; main/Hot: m@3:102 copy Hot, m@3:38 call (budget)";
  plans_held "two plans that differ (g) around a loop site decided alike (s, in a for-of over a parameter Constant_arrays holds, so u owns no site); u copied Cold and Hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction s(a: i64): i64 { return a * 3; }\nfunction u(a: i64, items: i64[]): i64 { let t: i64 = g(a); for (const x of items) t = t + s(x); return t; }\nfunction main(): void { const items: i64[] = [1, 2]; console.log(u(1, items)); let s: i64 = 0; for (let i: i64 = 0; i < 2; i++) s = s + u(i, items); console.log(s); }\nmain();" "_start/Cold (lowered): main@5:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; s/Cold (lowered): ; s/Hot: ; u/Cold (lowered): s@3:92 copy Hot, g@3:55 call (size); u/Hot: s@3:92 copy Hot, g@3:55 copy Hot; main/Cold (lowered): u@4:138 copy Hot, u@4:67 copy Cold; main/Hot: u@4:138 copy Hot, u@4:67 call (budget)";
  check_text "that for-of, unrolled" (unrolled "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction s(a: i64): i64 { return a * 3; }\nfunction u(a: i64, items: i64[]): i64 { let t: i64 = g(a); for (const x of items) t = t + s(x); return t; }\nfunction main(): void { const items: i64[] = [1, 2]; console.log(u(1, items)); let s: i64 = 0; for (let i: i64 = 0; i < 2; i++) s = s + u(i, items); console.log(s); }\nmain();") "unrolled";
  plans_held "the plant whose m has a Cold copy (g called) and Hot copies (g copied)"
    (read_file "../test_programs/wasm/plants/trap-inline-hot-cold-copies.kava")
    "_start/Cold (lowered): main@24:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; m/Cold: g@10:17 call (size); m/Hot (lowered): g@10:17 copy Hot; main/Cold (lowered): m@21:57 call (budget), m@18:46 copy Hot, m@16:16 copy Cold; main/Hot: m@21:57 call (budget), m@18:46 copy Hot, m@16:16 call (budget)";
  plans_held "an owner function (Owned_frees) of 78-160 nodes at a loop site: called, barred"
    "type R = { n: number, parts: number[] };\nfunction made(i: i64): own R[] { own const rs: R[] = []; rs.push({ n: toNumber(i), parts: [1, 2] }); return rs; }\nfunction h(i: i64): number { own const rs: R[] = made(i); let t: number = 0; for (const r of rs) t = t + r.n; return t + toNumber(i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i); }\nfunction main(): void { let t: number = 0; for (let i: i64 = 0; i < 3; i++) t = t + h(i); console.log(t); }\nmain();" "_start/Cold (lowered): main@5:5 call (holds a proved loop); made/Cold: ; made/Hot (lowered): ; h/Cold: made@3:54 call (owns an allocation site); h/Hot (lowered): made@3:54 call (owns an allocation site); main/Cold (lowered): h@4:86 call (owns an allocation site); main/Hot: h@4:86 call (owns an allocation site)";
  check_text "near miss: the same plant with no owner functions given: h copied Hot (the bar is Owned_frees')"
    (plans ~owners:false "type R = { n: number, parts: number[] };\nfunction made(i: i64): own R[] { own const rs: R[] = []; rs.push({ n: toNumber(i), parts: [1, 2] }); return rs; }\nfunction h(i: i64): number { own const rs: R[] = made(i); let t: number = 0; for (const r of rs) t = t + r.n; return t + toNumber(i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i); }\nfunction main(): void { let t: number = 0; for (let i: i64 = 0; i < 3; i++) t = t + h(i); console.log(t); }\nmain();") "_start/Cold (lowered): main@5:5 call (holds a proved loop); made/Cold: ; made/Hot (lowered): ; h/Cold (lowered): made@3:54 call (owns an allocation site); h/Hot: made@3:54 call (owns an allocation site); main/Cold (lowered): h@4:86 copy Hot; main/Hot: h@4:86 copy Hot";
  plans_held "the 2x arm: a caller of ~150 nodes takes two 140-node copies, its third a call (budget)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; let z: i64 = 1; z = z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z; for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); console.log(t + z); }\nmain();" "_start/Cold (lowered): main@3:5 call (size); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:496 call (budget), g@2:449 copy Hot, g@2:402 copy Hot; main/Hot: g@2:496 call (budget), g@2:449 copy Hot, g@2:402 copy Hot";
  plans_held "the plan cap: a caller of ~700 nodes stops its 140-node copies at 1,600 (plan cap)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; let z: i64 = 1; z = z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z; for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); for (let i: i64 = 0; i < 3; i++) t = t + g(i); console.log(t + z); }\nmain();" "_start/Cold (lowered): main@3:5 call (size); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:1831 call (plan cap), g@2:1784 call (plan cap), g@2:1737 call (plan cap), g@2:1690 copy Hot, g@2:1643 copy Hot, g@2:1596 copy Hot, g@2:1549 copy Hot, g@2:1502 copy Hot; main/Hot: g@2:1831 call (plan cap), g@2:1784 call (plan cap), g@2:1737 call (plan cap), g@2:1690 copy Hot, g@2:1643 copy Hot, g@2:1596 copy Hot, g@2:1549 copy Hot, g@2:1502 copy Hot";
  (* The race this was made for: step and f inlined, main owning sites. *)
  verdict "nibble" (read_file "../benchmark_kava_programs/nibble_machine.kava")
    "step: inlinable (cold 49, hot 49 nodes); f: inlinable (cold 77, hot 77 nodes); main: owns an allocation site (cold 181, hot 181 nodes)";
  (* The copies: no call left where the verdict is inlined, the call kept
     beside it where it is not. *)
  let names = "function add(a: i64, b: i64): i64 { return a + b; }\nfunction fib(n: i64): i64 { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }\nfunction main(): void { console.log(add(1, 2), fib(5)); }\nmain();" in
  calls_held "an inlined call is a copy" names ~caller:"main" ~callee:"add" "0 calls";
  calls_held "a recursive call stays a call" names ~caller:"main" ~callee:"fib" "1 calls";
  let site = "function greet(s: string): string { return s + \"!\"; }\nfunction main(): void { console.log(greet(\"a\")); }\nmain();" in
  calls_held "a site's function stays a call" site ~caller:"main" ~callee:"greet" "1 calls";
  let exported = "function greet(s: string): string { return s + \"!\"; }\nfunction total(): i64 { return greet(\"a\").length; }" in
  calls_held ~exports:[ "total" ] "the same, with exports, is a copy" exported ~caller:"total" ~callee:"greet" "0 calls";
  (* A replaced object (Scalar_sites) passed to a copy, beside an object
     only read where it is made. `written` writes a field, so P is no value
     record (Value_records), whose literals are slots and no site. *)
  let scalar = "type P = { x: i64, y: i64 };\nfunction written(p: P): void { p.x = 0; }\nfunction sum(p: P): i64 { return p.x + p.y; }\nfunction main(): void { const p: P = { x: 1, y: 2 }; console.log(sum(p)); }\nmain();" in
  let read_here = "type P = { x: i64, y: i64 };\nfunction written(p: P): void { p.x = 0; }\nfunction main(): void { const p: P = { x: 1, y: 2 }; console.log(p.x + p.y); }\nmain();" in
  check_text "an object read only where it is made is replaced" (replaced read_here ~owner:"main") "1 replaced";
  check_text "the same object passed to a copy is not" (replaced scalar ~owner:"main") "0 replaced";
  calls_held "and its callee is a copy" scalar ~caller:"main" ~callee:"sum" "0 calls";
  (* A boxed value record (Value_records) freed at its function's return
     takes its nested records' blocks with it: one release_record for the
     box and one for each nested record, beside a box of no nested record. *)
  let made = "type V = { x: number, y: number };\ntype P = { a: V, b: V };\nfunction made(i: number): P { return { a: { x: i, y: 1 }, b: { x: 2, y: i } }; }\n" in
  calls_held "a boxed record holding two: its block and both nested ones released"
    (made ^ "type W = { p: P, s: string };\nfunction once(i: number): number { const w: W = { p: made(i), s: \"a\" }; return w.p.a.x; }\nconsole.log(once(1));")
    ~caller:"once" ~callee:"release_record" "3 calls";
  calls_held "near miss: a boxed record holding none: its block alone"
    (made ^ "type W = { v: V, s: string };\nfunction once(i: number): number { const w: W = { v: made(i).a, s: \"a\" }; return w.v.x; }\nconsole.log(once(1));")
    ~caller:"once" ~callee:"release_record" "1 calls";
  (* The census: a trap in a function copied twice is one trap, checked
     once, as without copies. *)
  check_text "a trap copied twice is one trap, checked once" (census "function half(a: i64, b: i64): i64 { return divTrunc(a, b); }\nfunction main(): void { console.log(half(9, 2), half(8, 2)); }\nmain();") "1 traps, 1 checked, 0 kept";
  (* Arguments: a literal for a parameter never written is a constant,
     beside a written parameter's literal and a computed argument (fresh)
     and a local's name (aliased). *)
  let args = "function g(a: i64, b: number, c: boolean, s: string, d: i64): i64 { d = d + 1; return a + d; }\nfunction main(): void { const x: i64 = 2; console.log(g(3, 1.5, true, \"t\", x)); }\nmain();" in
  check_text "literals for parameters never written" (planned args ~caller:"main") "constant, constant, constant, constant, fresh";
  let second = "function g(a: i64, b: i64): i64 { b = b + 1; return a + b; }\nfunction main(): void { const x: i64 = 2; console.log(g(x + 1, x)); }\nmain();" in
  check_text "a computed argument, a written parameter's local" (planned second ~caller:"main") "fresh, fresh";
  let third = "function g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { const x: i64 = 2; console.log(g(x, 7)); }\nmain();" in
  check_text "a local's name, a literal" (planned third ~caller:"main") "aliased, constant";
  (* A name read as a literal (Constant_bindings: a top-level constant) is
     planned as its literal; near miss, a top-level let: a fresh local. *)
  let named binding = binding ^ "\nfunction add(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { let x: i64 = 1; console.log(add(x, K)); }\nmain();" in
  check_text "a top-level constant's name: constant" (planned (named "const K: i64 = 7;") ~caller:"main") "aliased, constant";
  check_text "near miss: a top-level let's name: fresh" (planned (named "let K: i64 = 7;") ~caller:"main") "aliased, fresh";
  let global = "const G: i64 = 5;\nfunction g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { console.log(g(G, 7)); }\nmain();" in
  check_text "a top-level constant's name is its literal, as lowered" (planned global ~caller:"main") "constant, constant";
  check_text "near miss: a top-level let's name is fresh, as lowered"
    (planned ("let G: i64 = 5;\nfunction g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { console.log(g(G, 7)); }\nmain();") ~caller:"main") "fresh, constant";
  Printf.printf "LOWERING FACTS INLINING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
