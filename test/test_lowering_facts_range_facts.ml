open Harness

open Middle
open Wasm_lowering
open Lowering_facts

let proved text =
  match Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let arrays = Constant_arrays.of_program facts (Call_graph.of_program facts read.compilers_tree) read.compilers_tree.statements in
      let ranges = Range_facts.of_program facts ~arrays read.compilers_tree.statements in
      let named (trap : Trap.t) =
        let kind = match trap.operation with Integer_trap (Overflow, _) -> "sum" | Integer_trap (Compound _, _) -> "compound" | Integer_trap (Stepped _, _) -> "step" | _ -> "other" in
        Printf.sprintf "%s %d:%d" kind trap.position.line trap.position.column
      in
      let proved = List.filter (Range_facts.is_safe ranges) read.program_traps in
      let proved = List.sort (fun (a : Trap.t) (b : Trap.t) -> compare a.position.offset b.position.offset) proved in
      match proved with [] -> "none" | _ -> String.concat ", " (List.map named proved)

let twin_sum text ~twin =
  match Kava_program.read ~file:"plant.kava" text with
  | Error (refusal : Refusal.t) -> "kava refused: " ^ refusal.why
  | Ok read ->
      let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
      let arrays = Constant_arrays.of_program facts (Call_graph.of_program facts read.compilers_tree) read.compilers_tree.statements in
      let found = ref None in
      Tree_nodes.iter (function Tree_nodes.An_expression (Ast.Binary { operator = Ast.Add; _ } as e) when !found = None -> found := Some e | _ -> ()) read.compilers_tree.statements;
      let sum = Option.get !found in
      let offset = match sum with Ast.Binary { position; _ } -> position.offset | _ -> -1 in
      let twins = match sum with Ast.Binary b when twin -> [ Ast.Expression (Ast.Binary { b with right = b.right }) ] | _ -> [] in
      (match Range_facts.of_program facts ~arrays (read.compilers_tree.statements @ twins) with
       | _ -> "sites found"
       | exception Failure why ->
           if why = Printf.sprintf "kava bug: Range_facts: two nodes at byte %d hold one trap site" offset then "stopped, naming the sum's byte" else "stopped: " ^ why)

let census text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> Printf.sprintf "%d traps, %d checked, %d kept, %d elided" c.census.traps c.census.checked c.census.kept c.census.elided
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

let plant ?(before = "") body =
  before ^ "function f(xs: i64[], n: i64, m: i64, k: i32): i64 {\nlet t: i64 = 0;\n" ^ body
  ^ "\nreturn t;\n}\nfunction main(): void { console.log(f([1, 9, 4], 3, -2, 5)); }\nmain();"

let () =
  same "i < n, i++: proved"
    (proved (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; }")) "step 3:29";
  same "i < n, i = i + 1 last in a while: proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { t = t + xs[0]; i = i + 1; }")) "sum 4:38";
  same "i < xs.length, i += 1: proved"
    (proved (plant "for (let i: i64 = 0; i < xs.length; i += 1) { t = t + xs[i]; }")) "compound 3:37";
  same "near miss: a step of 2 (near 2^53 it passes the bound's end)"
    (proved (plant "for (let i: i64 = 0; i < n; i += 2) { t = t + xs[0]; }")) "none";
  same "a for-of's name over an array that keeps its literal: its items' hull"
    (proved (plant "const ps: i64[] = [1, 2, 3];\nfor (const p of ps) { const q: i64 = p + 1; t = t + q; }")) "sum 4:40";
  same "an item 0: its hull holds 0, and p - 1 stays inside"
    (proved (plant "const ps: i64[] = [0, 2, 3];\nfor (const p of ps) { const q: i64 = p - 1; t = t + q; }")) "sum 4:40";
  same "near miss: the array pushed later: no fact"
    (proved (plant "const ps: i64[] = [1, 2, 3];\nfor (const p of ps) { const q: i64 = p + 1; t = t + q; }\nps.push(4);")) "none";
  same "near miss: i stepped again in the body"
    (proved (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; i += 1; }")) "none";
  same "near miss: i written in the test"
    (proved (plant "let i: i64 = 0;\nwhile (i < (i = n)) { t = t + xs[0]; i = i + 1; }")) "none";
  same "near miss: a statement after the step in a while"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { i = i + 1; t = t + xs[0]; }")) "none";
  same "near miss: a do-while (its first trip is untested)"
    (proved (plant "let i: i64 = 0;\ndo { t = t + xs[0]; i = i + 1; } while (i < n);")) "none";
  same "near miss: a step up under i > m"
    (proved (plant "for (let i: i64 = 0; i > m; i++) { t = t + xs[0]; }")) "none";
  same "i <= 100: proved"
    (proved (plant "for (let i: i64 = 0; i <= 100; i++) { t = t + xs[0]; }")) "step 3:32";
  same "near miss: i <= n, n unbounded (n may be 2^53 - 1)"
    (proved (plant "for (let i: i64 = 0; i <= n; i++) { t = t + xs[0]; }")) "none";
  same "near miss: i <= 2^53 - 1 exactly"
    (proved (plant "for (let i: i64 = 0; i <= 9007199254740991; i++) { t = t + xs[0]; }")) "none";
  same "i <= 2^53 - 2: proved"
    (proved (plant "for (let i: i64 = 0; i <= 9007199254740990; i++) { t = t + xs[0]; }")) "step 3:45";
  same "near miss: an i32 compared as a double"
    (proved (plant "const big: number = 1e300;\nfor (let i: i32 = 0; i < big; i++) { t = t + xs[0]; }")) "none";
  same "an i64 compared as a double: kava refuses it first"
    (proved (plant "for (let i: i64 = 0; i < 2.5; i++) { t = t + xs[0]; }"))
    "kava refused: type: `i < 2.5` compares i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(i)`)";
  same "a limit the body writes: proved (only its value at the test matters)"
    (proved (plant "let e: i64 = n;\nfor (let i: i64 = 0; i < e; i++) { e = e - 1; t = t + xs[0]; }")) "step 4:29";
  same "i-- under i >= 0: proved"
    (proved (plant "for (let i: i64 = n; i >= 0; i--) { t = t + xs[0]; }")) "step 3:30";
  same "near miss: i-- under i >= m, m unbounded"
    (proved (plant "for (let i: i64 = n; i >= m; i--) { t = t + xs[0]; }")) "none";
  same "i = i - 1 under i > m: proved"
    (proved (plant "let i: i64 = n;\nwhile (i > m) { t = t + xs[0]; i = i - 1; }")) "sum 4:38";
  same "near miss: i >= -(2^53 - 1) exactly"
    (proved (plant "for (let i: i64 = n; i >= -9007199254740991; i--) { t = t + xs[0]; }")) "none";
  same "an i32 index under an i32 bound: proved"
    (proved (plant "for (let i: i32 = 0; i < k; i++) { t = t + xs[0]; }")) "step 3:29";
  same "near miss: an i32 index under an i64 bound"
    (proved (plant "for (let i: i32 = 0; i < n; i++) { t = t + xs[0]; }")) "none";
  same "near miss: a top-level index (a called function could write it)"
    (proved (plant ~before:"let g: i64 = 0;\n" "g = 0;\nwhile (g < n) { t = t + xs[0]; g = g + 1; }")) "none";
  same "near miss: a function inside writes the index"
    (proved (plant "let i: i64 = 0;\nfunction bump(): void { i += 5; }\nwhile (i < n) { bump(); i = i + 1; }")) "none";
  same "near miss: an arrow inside writes the index"
    (proved (plant "let i: i64 = 0;\nconst bump = (): void => { i = n; };\nwhile (i < n) { bump(); i = i + 1; }")) "none";
  same "a function inside with its own i: the loop's still proved"
    (proved (plant "let i: i64 = 0;\nfunction inner(): i64 { let i: i64 = 3; i += 1; return i; }\nwhile (i < n) { t = t + inner(); i = i + 1; }")) "sum 5:40";
  same "a remainder by a literal, plus a small literal: proved"
    (proved (plant "t = (n % 7) + 100;")) "sum 3:13";
  same "near miss: a remainder by a literal, plus an unbounded value"
    (proved (plant "t = (n % 7) + m;")) "none";
  same "any remainder, plus 1: proved (its size is below the divisor's)"
    (proved (plant "t = (n % m) + 1;")) "sum 3:13";
  same "near miss: a remainder of either sign, plus 2"
    (proved (plant "t = (n % m) + 2;")) "none";
  same "near miss: a divisor of only 0 gives no fact"
    (proved (plant "t = (n % 0) + 1;")) "none";
  same "a remainder of a count, plus 1, and the count's step: proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const left: i64 = i % n; t = left + 1; i = i + 1; }")) "sum 4:51, sum 4:62";
  same "near miss: a remainder of a count, plus 2 (the step alone proved)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const left: i64 = i % n; t = left + 2; i = i + 1; }")) "sum 4:62";
  same "squares' scan: left + 1, right++, right - left and i's step proved"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) {\nconst left: i64 = i % n;\nfor (let right: i64 = left + 1; right < n; right++) { t = right - left; }\ni = i + 1; }")) "sum 6:28, step 6:44, sum 6:65, sum 7:7";
  same "near miss: left of either sign (right - left could pass 2^53)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) {\nconst left: i64 = m % n;\nfor (let right: i64 = left + 1; right < n; right++) { t = right - left; }\ni = i + 1; }")) "sum 6:28, step 6:44, sum 7:7";
  same "a length less 1: proved"
    (proved (plant "t = xs.length - 1;")) "sum 3:15";
  same "near miss: a length plus 1"
    (proved (plant "t = xs.length + 1;")) "none";
  same "a local from 0 only stepped up, less 1: proved"
    (proved (plant "let c: i64 = 0;\nc++;\nt = c - 1;")) "sum 5:7";
  same "near miss: the local also written from a parameter"
    (proved (plant "let c: i64 = 0;\nc = n;\nc++;\nt = c - 1;")) "none";
  same "near miss: the local also written by a compound of a value"
    (proved (plant "let c: i64 = 0;\nc += n;\nt = c - 1;")) "none";
  same "near miss: two locals written from each other (a cycle has the type's range)"
    (proved (plant "let a: i64 = 0; let b: i64 = 0;\na = b; b = a;\nt = a + n;")) "none";
  same "a conditional of two literals, plus 100: proved"
    (proved (plant "const s: i64 = n > 0 ? 5 : -5;\nt = s + 100;")) "sum 4:7";
  same "a negated remainder, plus 1: proved"
    (proved (plant "const s: i64 = -(n % 10);\nt = s + 1;")) "sum 4:7";
  same "near miss: an i32 sum of i32 remainders by a large literal"
    (proved (plant "const a: i32 = k % 2000000000;\nconst b: i32 = a + a;\nt = toI64(b);")) "none";
  same "an i32 sum of i32 remainders by a small literal: proved"
    (proved (plant "const a: i32 = k % 1000;\nconst b: i32 = a + a;\nt = toI64(b);")) "sum 4:18";
  same "near miss: a for-of head writes the index: the front end refuses it first (Local_writes would count it, as Bound)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { for (i of xs) {} i = i + 1; }"))
    "kava refused: the program without its additions is not in the JavaScript subset: expected `;`, found `of`";
  same "near miss: a destructuring writes the index: kava refuses it first (Local_writes would count it, as Bound)"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { [i] = [n]; i = i + 1; }"))
    "kava refused: type: `i` is i64, and a pattern gives it a value with no known type: write `i` by itself, `i = ...`, where its value is held to its type, or bind the pattern's values to new names";
  same "near miss: an arrow declared in the body writes the index"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const f = (): void => { i = n; }; f(); i = i + 1; }")) "none";
  same "near miss: an object literal's method writes the index"
    (proved (plant "let i: i64 = 0;\nwhile (i < n) { const o = { m(): void { i = n; } }; o.m(); i = i + 1; }")) "none";
  same "near miss: a closure writes a local a sum reads"
    (proved (plant "let c: i64 = 0;\nconst f = (): void => { c = n; };\nf();\nt = c + 1;")) "none";
  same "a closure that writes another local: the sum proved"
    (proved (plant "let c: i64 = 0;\nconst f = (): void => { t = n; };\nf();\nt = c + 1;")) "sum 6:7";
  same "a compiled plant: the step elided, the sum checked"
    (census (plant "for (let i: i64 = 0; i < n; i++) { t = t + xs[0]; }")) "3 traps, 2 checked, 0 kept, 1 elided";
  same "identity: a twin sum at one offset stops loudly" (twin_sum (plant "t = t + 1;") ~twin:true) "stopped, naming the sum's byte";
  same "near miss: no twin" (twin_sum (plant "t = t + 1;") ~twin:false) "sites found";
  same "an i64's negation: its check elided" (census (plant "t = -n;")) "1 traps, 0 checked, 0 kept, 1 elided";
  same "near miss: an i32's negation is checked" (census (plant "const j: i32 = -k;\nt = toI64(j);")) "2 traps, 1 checked, 1 kept, 0 elided";
  finish "LOWERING FACTS RANGE FACTS"
