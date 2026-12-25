open Harness

open Wasm_backend
open Wasm_lowering
open Lowering_facts

let decided_as_compiled ?(owners = true) (read : Middle.Kava_program.read) facts escapes =
  if Program_facts.is_exported facts then Wasm_inlining.decided facts read.compilers_tree ~values:Value_records.none ~frees:None ~owner_functions:[]
  else
    let owned = Owned_frees.of_program read facts escapes in
    let scalars = Scalar_sites.of_program ~is_owner:(Owned_frees.is_owner owned) read facts escapes in
    Wasm_inlining.decided facts read.compilers_tree ~values:(Value_records.of_program read facts)
      ~frees:(Some (escapes, Pass_reset.proved_loops read facts escapes scalars, scalars))
      ~owner_functions:(if owners then Owned_frees.owner_functions owned else [])

let verdicts ?(exports = []) text =
  match Program_module.analysed ~file:"pin.kava" ~exports ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> String.concat "; " (Inlining.verdict_lines (decided_as_compiled read facts escapes))

let verdict ?exports what text expected = same what (verdicts ?exports text) expected

let plans ?owners text =
  match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> String.concat "; " (Inlining.plan_lines (decided_as_compiled ?owners read facts escapes))

let plans_held what text expected = same what (plans text) expected

let unrolled text =
  match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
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

let summed ~terms ~negated =
  let sum = String.concat " + " (List.init terms (fun _ -> "a")) in
  Printf.sprintf "function g(a: number): number { return %s; }\nprint_line(`${g(1)}`);" (if negated then "-(" ^ sum ^ ")" else sum)

let compiled ?(exports = []) text =
  match Program_module.compiled ~file:"pin.kava" ~exports ~keep:[] ~free_body:Listing text with
  | Compiled c -> Ok c
  | Kava_refused why -> Error ("kava refused: " ^ why)
  | Lowering_refused r -> Error r.what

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

let calls_held ?exports what text ~caller ~callee expected = same what (calls ?exports text ~caller ~callee) expected

let census text =
  match compiled text with
  | Error why -> "stopped: " ^ why
  | Ok c -> Printf.sprintf "%d traps, %d checked, %d kept" c.census.traps c.census.checked c.census.kept

let replaced text ~owner =
  match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let scalars = Scalar_sites.of_program read facts escapes in
      let n = ref 0 in
      List.iteri (fun i (s : Escapes.site) -> if s.owner = owner && Scalar_sites.is_replaced_site scalars i then incr n) (Escapes.sites escapes);
      Printf.sprintf "%d replaced" !n

let planned text ~caller =
  match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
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
            when !first = None && Program_facts.Binding_table.mem facts.functions binding -> let arguments = Ast.argument_elements arguments in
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
  verdict "a two-node sum" "function add(a: i64, b: i64): i64 { return a + b; }\nprint_line(`${add(1, 2)}`);" "add: inlinable (cold 4, hot 4 nodes)";
  verdict "at the bound" (summed ~terms:38 ~negated:true) "g: inlinable (cold 77, hot 77 nodes)";
  verdict "one node past the bound" (summed ~terms:39 ~negated:false) "g: inlinable (cold 78, hot 78 nodes)";
  verdict "a recursive function beside its plain callee"
    "function fib(n: i64): i64 { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }\nfunction inc(a: i64): i64 { return a + 1; }\nfunction top(n: i64): i64 { return inc(fib(n)); }\nprint_line(`${top(5)}`);"
    "fib: recursive (cold 19, hot 19 nodes); inc: inlinable (cold 4, hot 4 nodes); top: inlinable (cold 10, hot 10 nodes)";
  verdict "mutual recursion"
    "function even(n: i64): boolean { if (n === 0) return true; return odd(n - 1); }\nfunction odd(n: i64): boolean { if (n === 0) return false; return even(n - 1); }\nprint_line(`${even(4)}`);"
    "even: recursive (cold 13, hot 13 nodes); odd: recursive (cold 13, hot 13 nodes)";
  verdict "a site, in a module that frees" "function greet(s: string): string { return s + \"!\"; }\nprint_line(`${greet(\"a\")}`);"
    "greet: owns an allocation site (cold 4, hot 4 nodes)";
  verdict ~exports:[ "total" ] "the same site, in a module with exports"
    "function greet(s: string): string { return s + \"!\"; }\nfunction total(): i64 { return greet(\"a\").length; }"
    "greet: inlinable (cold 4, hot 4 nodes); total: inlinable (cold 9, hot 9 nodes)";
  verdict "a proved loop"
    "function mk(i: i64): i64 { const s: string = \"a\" + i; return s.length; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; ++i) c = c + mk(i); return c; }\nprint_line(`${h(3)}`);"
    "mk: owns an allocation site (cold 7, hot 7 nodes); h: holds a proved loop (cold 18, hot 18 nodes)";
  verdict "a loop no pass of which allocates"
    "function mk(i: i64): i64 { return i + 1; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; ++i) c = c + mk(i); return c; }\nprint_line(`${h(3)}`);"
    "mk: inlinable (cold 4, hot 4 nodes); h: inlinable (cold 22, hot 22 nodes)";
  verdict "a value record's field reads: the scalar twin's size"
    "type V = { x: number, y: number };\nfunction g(lent v: V): number { return v.x + v.y; }\nprint_line(`${g({ x: 1, y: 2 })}`);"
    "g: inlinable (cold 4, hot 4 nodes)";
  verdict "the scalar twin" "function g(x: number, y: number): number { return x + y; }\nprint_line(`${g(1, 2)}`);" "g: inlinable (cold 4, hot 4 nodes)";
  verdict "near miss: a reference record's field reads count"
    "type W = { x: number, s: string };\nfunction g(lent w: W): number { return w.x + w.x; }\nprint_line(`${g({ x: 1, s: \"a\" })}`);"
    "g: inlinable (cold 6, hot 6 nodes)";
  verdict "a value record's literal: its fields alone"
    "type V = { x: number, y: number };\nfunction mk(a: number): own V { return { x: a, y: a }; }\nown const v: V = mk(2);\nprint_line(`${v.x}`);"
    "mk: inlinable (cold 3, hot 3 nodes)";
  plans_held "a 78-160 callee: a loop site copies it, a straight site of a Cold body calls it"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { print_line(`${g(1)}`); let t: i64 = 0; for (let i: i64 = 0; i < 3; ++i) t = t + g(i); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@3:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; main/Cold (lowered): g@2:106 copy Hot, g@2:40 call (size); main/Hot: g@2:106 copy Hot, g@2:40 call (budget)";
  plans_held "a for's init runs once: its site is straight, the body's is a loop site"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; for (let i: i64 = g(1); i < 3; ++i) t = t + g(i); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@3:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; main/Cold (lowered): g@2:60 call (size), g@2:86 copy Hot; main/Hot: g@2:60 call (budget), g@2:86 copy Hot";
  plans_held "a for-of's iterable runs once: its site is straight, the body's is a loop site"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction row(n: i64): i64[] { return [n, n]; }\nfunction main(): void { let t: i64 = 0; for (const x of row(g(2))) t = t + g(x); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@4:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; row/Cold (lowered): ; row/Hot: ; main/Cold (lowered): row@3:60 call (owns an allocation site), g@3:62 call (size), g@3:77 copy Hot; main/Hot: row@3:60 call (owns an allocation site), g@3:62 call (budget), g@3:77 copy Hot";
  plans_held "hot through an inlined caller: h's Hot copy holds g's"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction h(a: i64): i64 { return g(a) + 1; }\nfunction main(): void { let t: i64 = 0; for (let i: i64 = 0; i < 3; ++i) t = t + h(i); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@4:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; h/Cold (lowered): g@2:35 call (size); h/Hot: g@2:35 copy Hot; main/Cold (lowered): h@3:83 copy Hot; main/Hot: h@3:83 copy Hot";
  plans_held "hot through a caller called, not copied: k's own body is lowered Hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction k(a: i64): i64 { return g(a) + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; for (let a: i64 = 0; a < 3; ++a) t = t + k(a); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@4:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; k/Cold: g@2:35 call (size); k/Hot (lowered): g@2:35 copy Hot; main/Cold (lowered): k@3:83 call (size); main/Hot: k@3:83 call (size)";
  plans_held "near miss: k called once, straight: lowered Cold, g a call"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction k(a: i64): i64 { return g(a) + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { print_line(`${k(2)}`); }\nmain();" "_start/Cold (lowered): main@4:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; k/Cold (lowered): g@2:35 call (size); k/Hot: g@2:35 copy Hot; main/Cold (lowered): k@3:40 call (size); main/Hot: k@3:40 call (size)";
  plans_held "a recursive function's sites are hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction r(n: i64): i64 { if (n < 1) return 0; return g(n) + r(n - 1); }\nprint_line(`${r(3)}`);" "_start/Cold (lowered): r@3:16 call (recursive); g/Cold (lowered): ; g/Hot: ; r/Cold: g@2:56 call (size), r@2:63 call (recursive); r/Hot (lowered): g@2:56 copy Hot, r@2:63 call (recursive)";
  plans_held "the budget: the deeper loop site copies, the shallower then calls (budget)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; for (let i: i64 = 0; i < 3; ++i) { t = t + g(i); for (let j: i64 = 0; j < 3; ++j) t = t + g(j); } print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@3:5 call (owns an allocation site); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:132 copy Hot, g@2:85 call (budget); main/Hot: g@2:132 copy Hot, g@2:85 call (budget)";
  plans_held "one function's Cold and Hot copies differ: m's straight g"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction m(a: i64): i64 { return g(a) + 1; }\nfunction main(): void { print_line(`${m(1)}`); let t: i64 = 0; for (let i: i64 = 0; i < 3; ++i) t = t + m(i); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@4:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; m/Cold (lowered): g@2:35 call (size); m/Hot: g@2:35 copy Hot; main/Cold (lowered): m@3:106 copy Hot, m@3:40 copy Cold; main/Hot: m@3:106 copy Hot, m@3:40 call (budget)";
  plans_held "two plans that differ (g) around a loop site decided alike (s, in a for-of over a parameter Constant_arrays holds, so u owns no site); u copied Cold and Hot"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction s(a: i64): i64 { return a * 3; }\nfunction u(a: i64, items: i64[]): i64 { let t: i64 = g(a); for (const x of items) t = t + s(x); return t; }\nfunction main(): void { const items: i64[] = [1, 2]; print_line(`${u(1, items)}`); let s: i64 = 0; for (let i: i64 = 0; i < 2; ++i) s = s + u(i, items); print_line(`${s}`); }\nmain();" "_start/Cold (lowered): main@5:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; s/Cold (lowered): ; s/Hot: ; u/Cold (lowered): s@3:92 copy Hot, g@3:55 call (size); u/Hot: s@3:92 copy Hot, g@3:55 copy Hot; main/Cold (lowered): u@4:142 copy Hot, u@4:69 copy Cold; main/Hot: u@4:142 copy Hot, u@4:69 call (budget)";
  same "that for-of, unrolled" (unrolled "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction s(a: i64): i64 { return a * 3; }\nfunction u(a: i64, items: i64[]): i64 { let t: i64 = g(a); for (const x of items) t = t + s(x); return t; }\nfunction main(): void { const items: i64[] = [1, 2]; print_line(`${u(1, items)}`); let s: i64 = 0; for (let i: i64 = 0; i < 2; ++i) s = s + u(i, items); print_line(`${s}`); }\nmain();") "unrolled";
  plans_held "the pin whose m has a Cold copy (g called) and Hot copies (g copied)"
    (read_file "../test_programs/wasm/tests/trap-inline-hot-cold-copies.kava")
    "_start/Cold (lowered): main@24:5 call (owns an allocation site); g/Cold (lowered): ; g/Hot: ; m/Cold: g@10:17 call (size); m/Hot (lowered): g@10:17 copy Hot; main/Cold (lowered): m@21:59 call (budget), m@18:46 copy Hot, m@16:18 copy Cold; main/Hot: m@21:59 call (budget), m@18:46 copy Hot, m@16:18 call (budget)";
  plans_held "an owner function (Owned_frees) of 78-160 nodes at a loop site: called, barred"
    "type R = { n: number, parts: number[] };\nfunction made(i: i64): own R[] { own const rs: R[] = []; rs.push({ n: to_number(i), parts: [1, 2] }); return rs; }\nfunction h(i: i64): number { own const rs: R[] = made(i); let t: number = 0; for (const r of rs) t = t + r.n; return t + to_number(i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i); }\nfunction main(): void { let t: number = 0; for (let i: i64 = 0; i < 3; ++i) t = t + h(i); print_line(`${t}`); }\nmain();" "_start/Cold (lowered): main@5:5 call (owns an allocation site); made/Cold: ; made/Hot (lowered): ; h/Cold: made@3:54 call (owns an allocation site); h/Hot (lowered): made@3:54 call (owns an allocation site); main/Cold (lowered): h@4:86 call (owns an allocation site); main/Hot: h@4:86 call (owns an allocation site)";
  same "near miss: the same pin with no owner functions given: h copied Hot (the bar is Owned_frees')"
    (plans ~owners:false "type R = { n: number, parts: number[] };\nfunction made(i: i64): own R[] { own const rs: R[] = []; rs.push({ n: to_number(i), parts: [1, 2] }); return rs; }\nfunction h(i: i64): number { own const rs: R[] = made(i); let t: number = 0; for (const r of rs) t = t + r.n; return t + to_number(i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i + i); }\nfunction main(): void { let t: number = 0; for (let i: i64 = 0; i < 3; ++i) t = t + h(i); print_line(`${t}`); }\nmain();") "_start/Cold (lowered): main@5:5 call (owns an allocation site); made/Cold: ; made/Hot (lowered): ; h/Cold (lowered): made@3:54 call (owns an allocation site); h/Hot: made@3:54 call (owns an allocation site); main/Cold (lowered): h@4:86 copy Hot; main/Hot: h@4:86 copy Hot";
  plans_held "the 2x arm: a caller of ~150 nodes takes two 140-node copies, its third a call (budget)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; let z: i64 = 1; z = z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z; for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); print_line(`${t + z}`); }\nmain();" "_start/Cold (lowered): main@3:5 call (owns an allocation site); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:496 call (budget), g@2:449 copy Hot, g@2:402 copy Hot; main/Hot: g@2:496 call (budget), g@2:449 copy Hot, g@2:402 copy Hot";
  plans_held "the plan cap: a caller of ~700 nodes stops its 140-node copies at 1,600 (plan cap)"
    "function g(a: i64): i64 { return a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a + a; }\nfunction main(): void { let t: i64 = 0; let z: i64 = 1; z = z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z + z; for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); for (let i: i64 = 0; i < 3; ++i) t = t + g(i); print_line(`${t + z}`); }\nmain();" "_start/Cold (lowered): main@3:5 call (owns an allocation site); g/Cold: ; g/Hot (lowered): ; main/Cold (lowered): g@2:1831 call (plan cap), g@2:1784 call (plan cap), g@2:1737 call (plan cap), g@2:1690 copy Hot, g@2:1643 copy Hot, g@2:1596 copy Hot, g@2:1549 copy Hot, g@2:1502 copy Hot; main/Hot: g@2:1831 call (plan cap), g@2:1784 call (plan cap), g@2:1737 call (plan cap), g@2:1690 copy Hot, g@2:1643 copy Hot, g@2:1596 copy Hot, g@2:1549 copy Hot, g@2:1502 copy Hot";
  verdict "nibble" (read_file "../benchmark_kava_programs/nibble_machine.kava")
    "step: inlinable (cold 49, hot 49 nodes); f: inlinable (cold 77, hot 77 nodes); main: owns an allocation site (cold 178, hot 178 nodes)";
  let names = "function add(a: i64, b: i64): i64 { return a + b; }\nfunction fib(n: i64): i64 { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }\nfunction main(): void { print_line(`${add(1, 2)} ${fib(5)}`); }\nmain();" in
  calls_held "an inlined call is a copy" names ~caller:"main" ~callee:"add" "0 calls";
  calls_held "a recursive call stays a call" names ~caller:"main" ~callee:"fib" "1 calls";
  let site = "function greet(s: string): string { return s + \"!\"; }\nfunction main(): void { print_line(`${greet(\"a\")}`); }\nmain();" in
  calls_held "a site's function stays a call" site ~caller:"main" ~callee:"greet" "1 calls";
  let exported = "function greet(s: string): string { return s + \"!\"; }\nfunction total(): i64 { return greet(\"a\").length; }" in
  calls_held ~exports:[ "total" ] "the same, with exports, is a copy" exported ~caller:"total" ~callee:"greet" "0 calls";
  let scalar = "type P = { x: i64, y: i64 };\nfunction written(p: P): void { p.x = 0; }\nfunction sum(p: P): i64 { return p.x + p.y; }\nfunction main(): void { const p: P = { x: 1, y: 2 }; print_line(`${sum(p)}`); }\nmain();" in
  let read_here = "type P = { x: i64, y: i64 };\nfunction written(p: P): void { p.x = 0; }\nfunction main(): void { const p: P = { x: 1, y: 2 }; print_line(`${p.x + p.y}`); }\nmain();" in
  same "an object read only where it is made is replaced" (replaced read_here ~owner:"main") "1 replaced";
  same "the same object passed to a copy is not" (replaced scalar ~owner:"main") "0 replaced";
  calls_held "and its callee is a copy" scalar ~caller:"main" ~callee:"sum" "0 calls";
  let made = "type V = { x: number, y: number };\ntype P = { a: V, b: V };\nfunction made(i: number): P { return { a: { x: i, y: 1 }, b: { x: 2, y: i } }; }\n" in
  calls_held "a boxed record holding two: its block and both nested ones released"
    (made ^ "type W = { p: P, s: string };\nfunction once(i: number): number { const w: W = { p: made(i), s: \"a\" }; return w.p.a.x; }\nprint_line(`${once(1)}`);")
    ~caller:"once" ~callee:"release_record" "3 calls";
  calls_held "near miss: a boxed record holding none: its block alone"
    (made ^ "type W = { v: V, s: string };\nfunction once(i: number): number { const w: W = { v: made(i).a, s: \"a\" }; return w.v.x; }\nprint_line(`${once(1)}`);")
    ~caller:"once" ~callee:"release_record" "1 calls";
  same "a trap copied twice is one trap, checked once" (census "function half(a: i64, b: i64): i64 { return div_trunc(a, b); }\nfunction main(): void { print_line(`${half(9, 2)} ${half(8, 2)}`); }\nmain();") "1 traps, 1 checked, 0 kept";
  let args = "function g(a: i64, b: number, c: boolean, s: string, d: i64): i64 { d = d + 1; return a + d; }\nfunction main(): void { const x: i64 = 2; print_line(`${g(3, 1.5, true, \"t\", x)}`); }\nmain();" in
  same "literals for parameters never written" (planned args ~caller:"main") "constant, constant, constant, constant, fresh";
  let second = "function g(a: i64, b: i64): i64 { b = b + 1; return a + b; }\nfunction main(): void { const x: i64 = 2; print_line(`${g(x + 1, x)}`); }\nmain();" in
  same "a computed argument, a written parameter's local" (planned second ~caller:"main") "fresh, fresh";
  let third = "function g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { const x: i64 = 2; print_line(`${g(x, 7)}`); }\nmain();" in
  same "a local's name, a literal" (planned third ~caller:"main") "aliased, constant";
  let named binding = binding ^ "\nfunction add(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { let x: i64 = 1; print_line(`${add(x, K)}`); }\nmain();" in
  same "a top-level constant's name: constant" (planned (named "const K: i64 = 7;") ~caller:"main") "aliased, constant";
  same "near miss: a top-level let's name: fresh" (planned (named "let K: i64 = 7;") ~caller:"main") "aliased, fresh";
  let global = "const G: i64 = 5;\nfunction g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { print_line(`${g(G, 7)}`); }\nmain();" in
  same "a top-level constant's name is its literal, as lowered" (planned global ~caller:"main") "constant, constant";
  same "near miss: a top-level let's name is fresh, as lowered"
    (planned ("let G: i64 = 5;\nfunction g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { print_line(`${g(G, 7)}`); }\nmain();") ~caller:"main") "fresh, constant";
  finish "LOWERING FACTS INLINING"
