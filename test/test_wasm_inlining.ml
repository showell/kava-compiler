(* The wasm inliner (wasm/lowering/inlining.ml, W9): each verdict beside
   its near miss, held exactly; then the lowering's copies (below). Its
   line: `WASM INLINING: N of N cases`. *)

open Wasm_backend
open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check_text what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* A plant's verdict lines, joined by "; ", or what stopped it. *)
let verdicts ?(exports = []) text =
  match Program_module.analysed ~file:"plant.kava" ~exports text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let frees =
        if Program_facts.is_exported facts then None
        else
          let scalars = Scalar_sites.of_program read facts escapes in
          Some (escapes, Pass_reset.proved_loops read facts escapes scalars, scalars)
      in
      let values = if Program_facts.is_exported facts then Value_records.none else Value_records.of_program read facts in
      String.concat "; " (Inlining.verdict_lines (Inlining.decided facts read.compilers_tree ~values ~frees))

let verdict ?exports what text expected = check_text what (verdicts ?exports text) expected

(* A number function of [terms] additions of its parameter, negated when
   [negated]: 2 terms - 1 nodes for the sum, 1 for the return, 1 for the
   negation. *)
let summed ~terms ~negated =
  let sum = String.concat " + " (List.init terms (fun _ -> "a")) in
  Printf.sprintf "function g(a: number): number { return %s; }\nconsole.log(g(1));" (if negated then "-(" ^ sum ^ ")" else sum)

(* The module of a plant, or what stopped it. *)
let compiled ?(exports = []) text =
  match Program_module.compiled ~file:"plant.kava" ~exports ~free_body:Listing text with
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
  match Program_module.analysed ~file:"plant.kava" ~exports:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) ->
      let scalars = Scalar_sites.of_program read facts escapes in
      let n = ref 0 in
      List.iteri (fun i (s : Escapes.site) -> if s.owner = owner && Scalar_sites.is_replaced_site scalars i then incr n) (Escapes.sites escapes);
      Printf.sprintf "%d replaced" !n

(* The plan of the first call of a top-level function [caller] makes:
   each argument's kind, joined by ", ". *)
let planned text ~caller =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, escapes) -> (
      let scalars = Scalar_sites.of_program read facts escapes in
      let t = Inlining.decided facts read.compilers_tree ~values:(Value_records.of_program read facts) ~frees:(Some (escapes, Pass_reset.proved_loops read facts escapes scalars, scalars)) in
      let f = List.find (fun (f : Program_facts.top_function) -> f.definition.name = caller) facts.function_order in
      let first = ref None in
      Middle.Tree_nodes.iter
        (function
          | Middle.Tree_nodes.An_expression (Ast.Call { callee = Name (_, Local { binding; _ }, _); arguments; _ })
            when !first = None && Program_facts.Binding_table.mem facts.functions binding ->
              first := Some (binding, arguments)
          | _ -> ())
        f.definition.statements;
      match !first with
      | None -> "no call"
      | Some (binding, arguments) -> (
          match Inlining.plan t ~in_start:false ~is_constant:(fun _ -> false) binding arguments with
          | None -> "a call"
          | Some p ->
              String.concat ", "
                (List.map (function Inlining.Fresh -> "fresh" | Aliased _ -> "aliased" | Constant _ -> "constant") p.arguments)))

let read_file path = In_channel.with_open_bin path In_channel.input_all

let () =
  (* Small: inlined; at the bound (Inlining.bound, 77) beside one node past it. *)
  verdict "a two-node sum" "function add(a: i64, b: i64): i64 { return a + b; }\nconsole.log(add(1, 2));" "add: inlined (4 nodes)";
  verdict "at the bound" (summed ~terms:38 ~negated:true) "g: inlined (77 nodes)";
  verdict "one node past the bound" (summed ~terms:39 ~negated:false) "g: too big (78 nodes)";
  (* Recursion: never; a plain callee of a recursive function, and its
     caller with the copy's size counted in, inlined. *)
  verdict "a recursive function beside its plain callee"
    "function fib(n: i64): i64 { if (n < 2) return n; return fib(n - 1) + fib(n - 2); }\nfunction inc(a: i64): i64 { return a + 1; }\nfunction top(n: i64): i64 { return inc(fib(n)); }\nconsole.log(top(5));"
    "fib: recursive (19 nodes); inc: inlined (4 nodes); top: inlined (10 nodes)";
  verdict "mutual recursion"
    "function even(n: i64): boolean { if (n === 0) return true; return odd(n - 1); }\nfunction odd(n: i64): boolean { if (n === 0) return false; return even(n - 1); }\nconsole.log(even(4));"
    "even: recursive (13 nodes); odd: recursive (13 nodes)";
  (* A site the function owns refuses it where the module frees; with
     exports nothing is freed, and the same body is inlined. *)
  verdict "a site, in a module that frees" "function greet(s: string): string { return s + \"!\"; }\nconsole.log(greet(\"a\"));"
    "greet: owns an allocation site (4 nodes)";
  verdict ~exports:[ "total" ] "the same site, in a module with exports"
    "function greet(s: string): string { return s + \"!\"; }\nfunction total(): i64 { return greet(\"a\").length; }"
    "greet: inlined (4 nodes); total: inlined (9 nodes)";
  (* A loop Pass_reset proves (its pass calls a function that allocates),
     beside the same loop calling a function that doesn't. *)
  verdict "a proved loop"
    "function mk(i: i64): i64 { const s: string = \"a\" + i; return s.length; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; i++) c = c + mk(i); return c; }\nconsole.log(h(3));"
    "mk: owns an allocation site (7 nodes); h: holds a proved loop (18 nodes)";
  verdict "a loop no pass of which allocates"
    "function mk(i: i64): i64 { return i + 1; }\nfunction h(n: i64): i64 { let c: i64 = 0; for (let i: i64 = 0; i < n; i++) c = c + mk(i); return c; }\nconsole.log(h(3));"
    "mk: inlined (4 nodes); h: inlined (22 nodes)";
  (* The size measure after value records: a value record's field read is
     its receiver's one local read, and its literal is its fields, so each
     body measures as its scalar twin; a reference record's beside it
     counts both. *)
  verdict "a value record's field reads: the scalar twin's size"
    "type V = { x: number, y: number };\nfunction g(lent v: V): number { return v.x + v.y; }\nconsole.log(g({ x: 1, y: 2 }));"
    "g: inlined (4 nodes)";
  verdict "the scalar twin" "function g(x: number, y: number): number { return x + y; }\nconsole.log(g(1, 2));" "g: inlined (4 nodes)";
  verdict "near miss: a reference record's field reads count"
    "type W = { x: number, s: string };\nfunction g(lent w: W): number { return w.x + w.x; }\nconsole.log(g({ x: 1, s: \"a\" }));"
    "g: inlined (6 nodes)";
  verdict "a value record's literal: its fields alone"
    "type V = { x: number, y: number };\nfunction mk(a: number): own V { return { x: a, y: a }; }\nconst v: V = mk(2);\nconsole.log(v.x);"
    "mk: inlined (3 nodes)";
  (* The race this was made for: step and f inlined, main owning sites. *)
  verdict "nibble" (read_file "../benchmark_kava_programs/nibble_machine.kava")
    "step: inlined (49 nodes); f: inlined (77 nodes); main: owns an allocation site (181 nodes)";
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
  let global = "const G: i64 = 5;\nfunction g(a: i64, b: i64): i64 { return a + b; }\nfunction main(): void { console.log(g(G, 7)); }\nmain();" in
  check_text "a global's name is fresh, as lowered" (planned global ~caller:"main") "fresh, constant";
  Printf.printf "WASM INLINING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
