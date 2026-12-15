(* The wasm inliner (wasm/lowering/inlining.ml, W9): each verdict beside
   its near miss, held exactly; then the lowering's copies (below). Its
   line: `WASM INLINING: N of N cases`. *)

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
          Some (escapes, Pass_reset.proved_loops read facts escapes scalars)
      in
      String.concat "; " (Inlining.verdict_lines (Inlining.decided facts read.compilers_tree ~frees))

let verdict ?exports what text expected = check_text what (verdicts ?exports text) expected

(* A number function of [terms] additions of its parameter, negated when
   [negated]: 2 terms - 1 nodes for the sum, 1 for the return, 1 for the
   negation. *)
let summed ~terms ~negated =
  let sum = String.concat " + " (List.init terms (fun _ -> "a")) in
  Printf.sprintf "function g(a: number): number { return %s; }\nconsole.log(g(1));" (if negated then "-(" ^ sum ^ ")" else sum)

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
  (* The race this was made for: step and f inlined, main owning sites. *)
  verdict "nibble" (read_file "../benchmark_kava_programs/nibble_machine.kava")
    "step: inlined (49 nodes); f: inlined (77 nodes); main: owns an allocation site (181 nodes)";
  Printf.printf "WASM INLINING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
