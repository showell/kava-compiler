(* The wasm lowering's refusals (wasm/lowering/lower_refusals.ml): a plant
   for each "not compiled yet" text, each held exactly, beside a near miss
   that compiles; and the i64 printing at kava's edges, ±(2^53 - 1), which
   oracles/wasm/extra runs. Its line: `WASM LOWERING: N of N cases`. *)

open Wasm_lowering
open Lowering_facts

let failures = ref 0
let checks = ref 0

let outcome_exporting exports text =
  match Program_module.compiled ~file:"plant.kava" ~exports ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

let outcome = outcome_exporting []

let check text expected =
  incr checks;
  let got = outcome text in
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" text got expected
  end

let check_value what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let refused text what = check text what
let compiled text = check text "compiled"

let () =
  (* Each refusal, then its near miss. *)
  compiled "function f(s: string[]): void { }\nconsole.log(1);";
  (* Typing_facts.result's three (x24 review F4), as wasm decides each: a
     Value compiles; Void compiles as a statement (wasm keeps refusing a
     `return` that passes a void call on, a function with no result type
     returning a value); Untyped's value is refused. *)
  compiled "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction t(): i64 { u(); return n; }\nconsole.log(t());";
  compiled "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction a(): void { n += 1; }\nu();\na();\nconsole.log(n);";
  refused "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction w() { return u(); }\nw();\nconsole.log(n);" "a value returned from a function with no result type";
  refused "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction k() { return n; }\nk();\nconsole.log(n);" "a value returned from a function with no result type";
  compiled "const s: string[] = [\"a\", \"b\"];\nconsole.log(s.join(\", \"));";
  compiled "const z: number = 1;\nconsole.log([\"a\", \"b\"].join(\", \"), z);";
  refused "const z: number = 1;\nconsole.log([\"a\", \"b\"].push(\"c\"), z);" "a method of an array written with no typed place";
  compiled "const b: boolean = [\"a\", \"b\"] === [\"a\"];\nconsole.log(b);";
  compiled "const s: i64[][] = [[1], []];\nfor (const row of s) row.push(2);\nconsole.log(s.length);";
  compiled "function f(s: number[]): void { }\nconsole.log(1);";
  compiled "function f(s: string): void { console.log(s); }\nf(\"a\");";
  compiled "const s: number = 1;\nconsole.log(s);";
  compiled "const a: i64 = 7;\nconst b: i32 = -7;\nconsole.log(divTrunc(a, 2), divFloor(a, -2), divTrunc(b, 2), divFloor(b, 2));";
  compiled "let a: i32 = 1;\na = a + 1;\nconsole.log(a > 0);";
  compiled "let a: i32 = 1;\nconsole.log(a > 0, a === 1);";
  compiled "console.log(Math.round(1.5));";
  refused "console.log(Math.sign(1.5));" "`Math.sign`";
  compiled "const a: i64 = 7;\nconsole.log(Math.round(a));";
  compiled "const a: i32 = -3;\nconsole.log(Math.abs(a), Math.min(a, 1.5), Math.imul(a, a));";
  compiled "const a: i64 = -3;\nconsole.log(Math.abs(toNumber(a)), Math.min(toNumber(a), 1.5));";
  compiled "const a: i32 = -3;\nconst b: i64 = toI64(a);\nconst c: i32 = toI32(a);\nconsole.log(b, c);";
  compiled "const x: number = 2.5;\nconst b: i64 = toI64(x);\nconsole.log(b);";
  compiled "const a: i32 = 7;\nconsole.log(wrapI32(toNumber(a)));";
  compiled "console.log(Math.floor(1.5));";
  compiled "console.log(Math.min(1, 2));";
  compiled "console.log(\"a\" + \"b\");";
  compiled "const s: string = \"ab\";\nconsole.log(s.toUpperCase(), s.trim(), s.repeat(2), s.padEnd(4, \".\"), s.replaceAll(\"a\", \"b\"), s.split(\"\").join(\",\"));";
  (* Near miss: a string method String_methods doesn't lower (kava's arity
     rule holds every one it does to its count). *)
  refused "const s: string = \"ab\";\nconsole.log(s.padStart(4, \".\"));"
    "the string method `padStart` of 2 arguments (W5 lowers length, slice, charCodeAt, indexOf, includes and indexOfFrom; String_methods trim, toUpperCase, toLowerCase, repeat, padEnd, replaceAll and split)";
  compiled "const s: string = \"ab\";\nconsole.log(s.slice(0, 1), s.charCodeAt(0), s.indexOf(\"b\"), s.includes(\"a\"), s.length);";
  compiled "console.log(\"a\", \"b\");";
  compiled "const x: number = 1;\nconsole.log(`${x}`);";
  refused "const a: i32 = 2;\nconsole.log(a ** 2);" "the operator `**`";
  compiled "const x: i32 = 6;\nconsole.log(x & 3, x >>> 1, x << 31);";
  compiled "const x: number = 6;\nconsole.log(x % 3);";
  refused "console.log(typeof 1);" "`typeof`";
  refused "console.log(\"10\" < 9);" "an order compared between values of kinds that are never equal";
  compiled "console.log(\"1\" === 1, 1 !== \"1\");";
  compiled "console.log(\"10\" < \"9\");";
  compiled "const xs: i32[] = [1, 2, 3];\nfor (const v of xs.slice(0, 2)) console.log(v);";
  refused "const x: number = 1;\nconsole.log(x ?? 2);" "the operator `??`";
  refused "const x: number = 1;\nconsole.log(x && 2);" "`&&` or `||` of values that are not booleans";
  compiled "const x: boolean = true;\nconsole.log(x && false);";
  refused "function f(): number { return 1; }\nconsole.log(f);" "a function used as a value";
  refused "function f(): void { function g(): void { } g(); }\nf();" "a function declared inside a function";
  compiled "function g(): void { }\nfunction f(): void { g(); }\nf();";
  refused "let x: number = 1;\nconsole.log(x = 2);" "an assignment used as a value";
  (* Untyped code's operands, of any kind, each refused by name where Lower
     takes another (never kava's bug), beside its near miss. *)
  compiled "console.log(indexOfFrom(\"a\", \"b\", 0));\nconsole.log(\"hello\".indexOf(\".\") + 1, \"ab\".length | 0, -\"ab\".length);";
  (* Untyped arithmetic on a builtin's answer is JavaScript's own, a number
     (Node_kinds.operator_kind), in an unjudged program and in a judged
     one's untyped code; `| 0` an integer. *)
  (* Top-level constants (Constant_bindings): a `const` of a literal, read as
     its number; near misses: a `let`, an operation, a function's own. *)
  let constants text =
    match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
    | Error why -> why
    | Ok (read, facts, _) ->
        String.concat ","
          (List.filter_map
             (fun (s : Ast.statement) ->
               match s with
               | Declare (_, [ { pattern = Leaf (To_name (name, Local { binding; _ }, _)); _ } ]) ->
                   Option.map (fun (_, v) -> Printf.sprintf "%s=%g" name v)
                     (Option.bind (Constant_bindings.constant facts.constant_bindings (Constant_bindings.carried_table ()) binding) Constant_bindings.number)
               | _ -> None)
             read.compilers_tree.statements)
  in
  check_value "a top-level const of a literal is a constant, negated too"
    (constants "const BASE: i64 = 10000000;\nconst N: i64 = -3;\nconst H: number = 0.5;\nconsole.log(BASE + N, H);") "BASE=1e+07,N=-3,H=0.5";
  check_value "near miss: a let, and a const of an operation, are no constants"
    (constants "let B: i64 = 5;\nconst C: i64 = 2 * 3;\nB = B + C;\nconsole.log(B, C);") "";
  let natural_kind text =
    match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
    | Error why -> why
    | Ok (read, facts, _) -> (
        match List.rev read.compilers_tree.statements with
        | Ast.Expression (Call { arguments; _ }) :: _ ->
            String.concat ","
              (List.filter_map
                 (function
                   | Ast.Single e -> Some (match Node_kinds.natural facts e with Some Value_kind.Number -> "f64" | Some Integer -> "i64" | Some _ -> "other" | None -> "none")
                   | Spread _ -> None)
                 arguments)
        | _ -> "no console.log")
  in
  let own_line = "console.log(\"ab\".length % 0, \"ab\".indexOf(\"x\") / 2, \"ab\".length * 1e300, -\"ab\".indexOf(\"a\"), \"ab\".length | 0);" in
  check_value "untyped arithmetic, unjudged" (natural_kind own_line) "f64,f64,f64,f64,i64";
  check_value "untyped arithmetic, judged" (natural_kind ("console.log(indexOfFrom(\"a\", \"b\", 0));\n" ^ own_line)) "f64,f64,f64,f64,i64";
  (* A literal's kind: typing's where a want or a sibling settled it
     (Typing_facts.literal_shapes), else kava's rule by its place
     (Program_facts.wantless: a bitwise operand is an integer), else none. *)
  let judged = "console.log(indexOfFrom(\"a\", \"b\", 0));\n" in
  check_value "a bitwise operation of literals is an integer's" (natural_kind (judged ^ "console.log(1 << 31, ~0);")) "i64,i64";
  check_value "near miss: an arithmetic of literals nothing settles has no kind" (natural_kind (judged ^ "console.log(2 * 3, 7);")) "none,none";
  check_value "near miss: a fractional literal nothing settles has no kind (Node_kinds.literal: a number)" (natural_kind (judged ^ "console.log(2.5);")) "none";
  check_value "a literal beside an integer is the integer's" (natural_kind (judged ^ "const n: i64 = 4;\nconsole.log(n + 1, 1 + n);")) "i64,i64";
  check_value "typed arithmetic keeps its integer" (natural_kind "console.log(indexOfFrom(\"a\", \"b\", 0));\nconst s: string = \"ab\";\nconsole.log(s.length % 2);") "i64";
  refused "console.log(~true);" "`~` of a value that is not an integer";
  compiled "console.log(~1);";
  compiled "console.log(~-1, -1 | 0, 1 << 31);";
  refused "console.log(\"7\" | 0);" "a bitwise operator of a value that is not an integer";
  refused "console.log(Math.floor(1.5) | 0);" "a bitwise operator of a value that is not an integer";
  compiled "console.log(7 | 0);";
  refused "console.log(-true);" "`-` of a value that is not a number or an integer";
  refused "console.log(+\"3\");" "`+` of a value that is not a number or an integer";
  refused "console.log(\"3\" - 1);" "arithmetic of a value that is not a number or an integer";
  refused "console.log(true * true);" "arithmetic of a value that is not a number or an integer";
  compiled "console.log(\"3\" + 1);";
  refused "console.log(true && 1);" "`&&` or `||` of values that are not booleans";
  refused "console.log(true ? \"a\" : 1);" "a conditional whose arms are values of different kinds";
  compiled "console.log(true ? 2 : 1.5);";
  refused "console.log(\"abcd\".slice(\"1\", 4));" "the string method `slice` of a value that is not a number or an integer";
  refused "console.log(\"abc\".charCodeAt(\"1\"));" "the string method `charCodeAt` of a value that is not a number or an integer";
  refused "console.log(\"abc\".indexOf(1));" "`indexOf` of a value that is not a string";
  refused "console.log(indexOfFrom(\"abc\", \"b\", \"1\"));" "`indexOfFrom` from a place that is not a number or an integer";
  refused "console.log(Math.abs(\"3\"));" "`Math.abs` of a value that is not a number or an integer";
  (* Typing refuses an extra argument first (the x23 review's F1); the
     lowering's refusal stays behind it. *)
  refused "function sq(n: i32): i32 { return n * n; }\nconsole.log(sq(3, 4));"
    "kava refused: type: `sq` takes 1 parameter, and this call passes 2 arguments: pass exactly one for each parameter (JavaScript would drop the rest) (line 2, column 13)";
  compiled "function sq(n: i32): i32 { return n * n; }\nconsole.log(sq(3));";
  refused "function f() { return 1; }\nconsole.log(f());" "a value returned from a function with no result type";
  compiled "function f() { return; }\nf();";
  compiled "let x: number = 1;\nx = 2;\nconsole.log(x);";
  compiled "outer: for (let i: number = 0; i < 2; i++) { console.log(i); }";
  refused "const x: i32 = 1;\nblock: { if (x > 0) break block; console.log(x); }" "a label on a statement that is not a loop";
  compiled "for (let i: number = 0; i < 2; i++) { console.log(i); }";
  compiled "let i: number = 0;\nwhile (i < 3) { i++; switch (i) { case 1: break; } }";
  compiled "const o: { a: number } = { a: 1 };\nconsole.log(o.a);";
  refused "const o: { a: number } = { a: 1 };\nconsole.log(o);" "printing an object";
  compiled "const o: { a: number, b: string } = { b: \"x\", a: 1 };\no.a += 2;\no.b += \"y\";\nconsole.log(o.a, o.b);";
  refused "const xs: number[] = [1];\nconsole.log(xs);" "printing an array";
  compiled "const xs: number[] = [1];\nconsole.log(xs.length);";
  refused "const xs: number[] = [1];\nconsole.log(xs.pop());" "the method `pop` of an array (W6 lowers push, length and a string[]'s join; Array_methods slice of both ends, unshift and a boolean[]'s lastIndexOf of one value)";
  (* Near misses: lastIndexOf of an array that is not a boolean[], and a
     spread of an array of another type. *)
  refused "const xs: number[] = [1];\nconsole.log(xs.lastIndexOf(1));" "the method `lastIndexOf` of an array (W6 lowers push, length and a string[]'s join; Array_methods slice of both ends, unshift and a boolean[]'s lastIndexOf of one value)";
  compiled "const xs: number[] = [1];\nconsole.log(xs.push(2));";
  compiled "const xs: boolean[] = [true];\nconsole.log(`${xs[0]}`);";
  compiled "const xs: i64[] = [1];\nconst ys: i64[] = xs;\nconsole.log(xs === ys, xs !== ys);";
  compiled "console.log(Number(\"1\"));";
  compiled "const args: string[] = process.argv;\nconsole.log(args.length, Number(args[0]));";
  compiled "console.log(String(1));";
  compiled "const n: number = 0.5;\nconst k: i64 = 3;\nconsole.log(String(n), String(k) === \"3\");";
  refused "console.log(String(\"a\"));" "`String` of a value that is not a number or an integer";
  refused "console.log(String(true));" "`String` of a value that is not a number or an integer";
  refused "console.log(Symbol(1));" "a call of anything but a top-level function, Math's methods, toNumber, toI32, toI64, wrapI32, divTrunc, divFloor, indexOfFrom, Number or String of one value, or a string's methods";
  refused "console.log(Object);" "the global `Object`";
  refused "throw new Error(\"x\");" "throw";
  refused "const e = new Error(\"x\");\nconsole.log(1);" "`new` (classes come at W9)";
  compiled "console.log(Math.PI, Math.E);";
  compiled "const xs: number[] = [1];\nconsole.log(xs[0]);";
  refused "const z: number = 1;\nconst e = [];\ne.push(z);\nconsole.log(e.length);"
    "`e` has no type kava proves: type it (`e: T[]`, T the type its items hold)";
  compiled "const z: number = 1;\nconst e: number[] = [];\ne.push(z);\nconsole.log(e.length);";
  compiled "const xs: i32[] = [1];\nxs[1] = 2;\nfor (const x of xs) console.log(x);";
  refused "console.log(null);" "null or undefined";
  refused "try { console.log(1); } catch (e) { }" "try";
  refused "let x;\nx = 1;\nconsole.log(x);" "a declaration with no value";
  compiled "const x: i32 = 1;\nconsole.log(~x);";
  compiled "for (let i: number = 0; i < 2; i++) { inner: for (;;) { break inner; } }";
  refused "const f = (x: number): number => x;\nconsole.log(1);" "a function value (closures come later)";
  compiled "const s: string = \"ab\";\nfor (const c of s) console.log(c);";
  (* A string literal's integer answer is refused as a typed string's is,
     the same words but for the operand's spelling. *)
  check "const z: number = 1;\nconsole.log(\"abc\".length + 0.5);"
    "kava refused: type: `\"abc\".length + 0.5` adds i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(\"abc\".length)`) (line 2, column 18)";
  check "const s: string = \"abc\";\nconsole.log(s.length + 0.5);"
    "kava refused: type: `s.length + 0.5` adds i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(s.length)`) (line 2, column 13)";
  check "const z: number = 1;\nconsole.log(\"abcd\".indexOf(\"d\") / 2);"
    "kava refused: type: `\"abcd\".indexOf(\"d\") / 2` divides i64s, and its answer is a fraction: write `divTrunc(\"abcd\".indexOf(\"d\"), 2)`, or convert both (`toNumber`) (line 2, column 19)";
  check "const s: string = \"abcd\";\nconsole.log(s.indexOf(\"d\") / 2);"
    "kava refused: type: `s.indexOf(\"d\") / 2` divides i64s, and its answer is a fraction: write `divTrunc(s.indexOf(\"d\"), 2)`, or convert both (`toNumber`) (line 2, column 13)";
  compiled "function f(): void { console.log(\"abc\".length + 1); }\nf();";
  (* An i64 prints through f64, exactly at kava's edges. *)
  compiled "const a: i64 = 9007199254740991;\nconst b: i64 = -9007199254740991;\nconsole.log(a, b);";
  (* The export boundary (Lower_exports), each refusal beside its near
     miss. *)
  let exporting exports text expected =
    incr checks;
    let got = outcome_exporting exports text in
    if got <> expected then begin
      incr failures;
      Printf.printf "FAIL exports=%s %s\n  got      %s\n  expected %s\n" (String.concat "," exports) text got expected
    end
  in
  let f = "function f(a: i64, x: number, xs: number[]): i64 { return a; }\nconsole.log(1);" in
  exporting [ "f" ] f "compiled";
  exporting [ "g" ] f "the export `g`, which names no top-level function";
  exporting [ "f"; "f" ] f "the export `f`, named twice";
  exporting [ "main" ] f "the export `main`, a name the module's own exports take";
  exporting [ "heap" ] f "the export `heap`, a name the module's own exports take";
  let crossing what name = Printf.sprintf "%s crossing the export `%s` (a page passes and reads numbers, integers and arrays of number or i32)" what name in
  exporting [ "s" ] "function s(): string { return \"a\"; }\nconsole.log(1);" (crossing "a string" "s");
  exporting [ "b" ] "function b(x: boolean): number { return 1; }\nconsole.log(1);" (crossing "a boolean" "b");
  (* An array crosses only with its items doubles, read in place as a
     Float64Array: a boolean[]'s bytes, an i64[]'s words and an array of
     values are refused, and an object; number[] and i32[] are the near
     misses. *)
  exporting [ "v" ] "function v(x: number): boolean[] { return [true]; }\nconsole.log(1);" (crossing "an array of boolean" "v");
  exporting [ "v" ] "function v(xs: i64[]): number { return 1; }\nconsole.log(1);" (crossing "an array of i64" "v");
  exporting [ "v" ] "function v(xs: string[]): number { return 1; }\nconsole.log(1);" (crossing "an array of string" "v");
  exporting [ "v" ] "type P = { a: number };\nfunction v(p: P): number { return p.a; }\nconsole.log(1);" (crossing "an object" "v");
  exporting [ "v" ] "type P = { a: number };\nfunction v(x: number): P { return { a: x }; }\nconsole.log(1);" (crossing "an object" "v");
  exporting [ "v" ] "function v(xs: i32[]): number[] { return [1]; }\nconsole.log(1);" "compiled";
  exporting [ "v" ] "function v(x: number): void { }\nconsole.log(1);" "compiled";
  let argv = "function v(x: number): void { }\nconst args: string[] = process.argv;\nconsole.log(args.length);" in
  exporting [ "v" ] argv "process.argv in a module with exports (a page passes no arguments)";
  exporting [] argv "compiled";
  (* A module with exports imports fd_write and proc_exit alone, so a
     page's two imports load it; one with none imports all four. *)
  let imports exports =
    match Program_module.compiled ~file:"plant.kava" ~exports ~keep:[] ~free_body:Listing "function v(x: number): void { }\nconsole.log(1);" with
    | Compiled { wasm; _ } -> String.concat "," (List.map (fun (i : Wasm_backend.Wasm_module.function_import) -> i.name) wasm.function_imports)
    | _ -> "not compiled"
  in
  check_value "imports with exports" (imports [ "v" ]) "fd_write,proc_exit";
  check_value "imports with none" (imports []) "fd_write,proc_exit,args_sizes_get,args_get";
  (* W8's Q1: a top-level binding no function names is `_start`'s local in a
     module that frees; one a function names, and every one in a module with
     exports, stays a global (past the heap's and process.argv's two). *)
  let globals exports text =
    match Program_module.compiled ~file:"plant.kava" ~exports ~keep:[] ~free_body:Listing text with
    | Compiled { wasm; _ } -> string_of_int (List.length wasm.globals)
    | _ -> "not compiled"
  in
  let two = "let s: string = \"\";\nlet n: i32 = 0;\nfunction v(x: number): number { return x + n; }\nfor (let i: i32 = 0; i < 3; i++) s = s + \"ab\";\nconsole.log(s.length, v(1));" in
  check_value "top-level bindings a function names, as globals" (globals [] two) "3";
  check_value "top-level bindings in a module with exports, as globals" (globals [ "v" ] two) "4";
  (* A sort with its comparator written at the call (Comparators,
     Lower_refusals.comparator_checked): a statement of its own, the
     comparator reading only, each refusal beside its near miss. *)
  compiled "const xs: number[] = [2, 1];\nxs.sort((a, b) => a - b);\nconsole.log(xs.length);";
  refused "const xs: number[] = [2, 1];\nconst ys: number[] = xs.sort((a, b) => a - b);\nconsole.log(ys.length);"
    "a sort used as a value, or one whose comparator is not written at its call (kava sorts in a statement of its own, `xs.sort((a, b) => ...);`)";
  compiled "function f(k: number): void {\n  const xs: number[] = [2, k];\n  xs.sort((a, b) => a - b);\n  console.log(xs.length);\n}\nf(1);";
  refused "function f(k: number): void {\n  const xs: number[] = [2, 1];\n  xs.sort((a, b) => a - b + k);\n  console.log(xs.length);\n}\nf(1);"
    "a sort's comparator that names a variable outside it (a local of the function, block or loop around its sort) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  console.log(a);\n  return a - b;\n});\nconsole.log(xs.length);"
    "a sort's comparator that prints (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "const ws: string[] = [\"b\", \"a\"];\nws.sort((a, b) => (a < b ? -1 : 1));\nconsole.log(ws.length);";
  refused "const ws: string[] = [\"b\", \"a\"];\nws.sort((a, b) => (a + \"x\" < b + \"x\" ? -1 : 1));\nconsole.log(ws.length);"
    "a sort's comparator that joins strings (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "type P = { n: number };\nconst ps: P[] = [{ n: 2 }, { n: 1 }];\nps.sort((a, b) => {\n  a.n = 0;\n  return a.n - b.n;\n});\nconsole.log(ps.length);"
    "a sort's comparator that writes something but its own locals (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "function g(a: number): number {\n  let t: number = a;\n  t = t + 1;\n  return t;\n}\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => g(a) - g(b));\nconsole.log(xs.length);";
  refused "let total: number = 0;\nfunction g(a: number): number {\n  total = total + 1;\n  return a;\n}\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => g(a) - b);\nconsole.log(xs.length, total);"
    "a sort's comparator that writes something but its own locals (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const shift: number[] = [1];\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => a - b + toNumber(shift.length));\nconsole.log(xs.length);"
    "a sort's comparator that names the top-level array or record `shift` (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "const shift: number = 1;\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => a - b + shift);\nconsole.log(xs.length);";
  refused "const rows: number[][] = [[2], [1]];\nfunction h(r: number[]): number {\n  r.sort((p, q) => p - q);\n  return r[0];\n}\nrows.sort((a, b) => h(a) - h(b));\nconsole.log(rows.length);"
    "a sort's comparator that sorts (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => `${a}` < `${b}` ? -1 : 1);\nconsole.log(xs.length);"
    "a sort's comparator that writes a template (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const bs: boolean[] = [true, false];\nbs.sort((a, b) => (a ? 1 : 0) - (b ? 1 : 0));\nconsole.log(bs.length);"
    "a sort of anything but an array of numbers, integers, strings, arrays or objects";
  compiled "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const d: number = a - b;\n  return d;\n});\nconsole.log(xs.length);";
  (* An object literal is refused at its `{` (q174: Object_lit carried no
     place, so the refusal pointed at the comparator). *)
  check_value "a comparator's object literal is refused at its `{`"
    (match
       Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing
         "type P = { n: number };\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const p: P = { n: a };\n  return p.n - b;\n});\nconsole.log(xs.length);"
     with
     | Lowering_refused { what; position = Some at; _ } -> Printf.sprintf "%s (line %d, column %d)" what at.line at.column
     | Lowering_refused { what; position = None; _ } -> what ^ " (no place)"
     | Compiled _ -> "compiled"
     | Kava_refused why -> "kava refused: " ^ why)
    "a sort's comparator that writes an object (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals) (line 4, column 16)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const m: Map<string, i32> = new Map();\n  m.set(\"k\", 1);\n  return a - b;\n});\nconsole.log(xs.length);"
    "a sort's comparator that calls `new` (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  (* Text_methods.is_remade, kava's fact, against the keys wasm's
     String_methods routes: each routed key but split makes a new string,
     and no other key does. *)
  List.iter
    (fun key ->
      check_value ("Text_methods.is_remade " ^ key)
        (string_of_bool (Text_methods.is_remade key))
        (string_of_bool (Wasm_backend.String_methods.routine_of_key key <> None && key <> "split")))
    [ "trim"; "toUpperCase"; "toLowerCase"; "repeat"; "padEnd"; "replaceAll"; "split"; "slice"; "indexOf"; "charCodeAt"; "padStart"; "at" ];
  Printf.printf "WASM LOWERING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
