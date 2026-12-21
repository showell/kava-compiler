open Harness

open Wasm_lowering
open Lowering_facts

let outcome_exporting exports text =
  match Program_module.compiled ~file:"pin.kava" ~exports ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

let outcome = outcome_exporting []

let check text expected = same text (outcome text) expected

let refused text what = check text what
let compiled text = check text "compiled"

let () =
  compiled "function f(s: string[]): void { }\nprint_line(`${1}`);";
  compiled "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction t(): i64 { u(); return n; }\nprint_line(`${t()}`);";
  compiled "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction a(): void { n += 1; }\nu();\na();\nprint_line(`${n}`);";
  refused "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction w() { return u(); }\nw();\nprint_line(`${n}`);" "a value returned from a function with no result type";
  refused "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction k() { return n; }\nk();\nprint_line(`${n}`);" "a value returned from a function with no result type";
  compiled "const s: string[] = [\"a\", \"b\"];\nprint_line(`${s.join(\", \")}`);";
  compiled "const z: number = 1;\nprint_line(`${[\"a\", \"b\"].join(\", \")} ${z}`);";
  refused "const z: number = 1;\n[\"a\", \"b\"].push(\"c\");\nprint_line(`${z}`);" "a method of an array written with no typed place";
  compiled "const b: boolean = [\"a\", \"b\"] === [\"a\"];\nprint_line(`${b}`);";
  compiled "const s: i64[][] = [[1], []];\nfor (const row of s) row.push(2);\nprint_line(`${s.length}`);";
  compiled "function f(s: number[]): void { }\nprint_line(`${1}`);";
  compiled "function f(s: string): void { print_line(`${s}`); }\nf(\"a\");";
  compiled "const s: number = 1;\nprint_line(`${s}`);";
  compiled "const a: i64 = 7;\nconst b: i32 = -7;\nprint_line(`${div_trunc(a, 2)} ${div_floor(a, -2)} ${div_trunc(b, 2)} ${div_floor(b, 2)}`);";
  compiled "let a: i32 = 1;\na = a + 1;\nprint_line(`${a > 0}`);";
  compiled "let a: i32 = 1;\nprint_line(`${a > 0} ${a === 1}`);";
  compiled "print_line(`${Math.round(1.5)}`);";
  refused "print_line(`${Math.sign(1.5)}`);" "`Math.sign`";
  compiled "const a: i64 = 7;\nprint_line(`${Math.round(a)}`);";
  compiled "const a: i32 = -3;\nprint_line(`${Math.abs(a)} ${Math.min(a, 1.5)} ${Math.imul(a, a)}`);";
  compiled "const a: i64 = -3;\nprint_line(`${Math.abs(to_number(a))} ${Math.min(to_number(a), 1.5)}`);";
  compiled "const a: i32 = -3;\nconst b: i64 = to_i64(a);\nconst c: i32 = to_i32(a);\nprint_line(`${b} ${c}`);";
  compiled "const x: number = 2.5;\nconst b: i64 = to_i64(x);\nprint_line(`${b}`);";
  compiled "const a: i32 = 7;\nprint_line(`${wrap_i32(to_number(a))}`);";
  compiled "print_line(`${Math.floor(1.5)}`);";
  compiled "print_line(`${Math.min(1, 2)}`);";
  compiled "print_line(`${\"a\" + \"b\"}`);";
  compiled "const s: string = \"ab\";\nprint_line(`${s.to_upper_case()} ${s.trim()} ${s.repeat(2)} ${s.pad_end(4, \".\")} ${s.replace_all(\"a\", \"b\")} ${s.split(\"\").join(\",\")}`);";
  refused "const s: string = \"ab\";\nprint_line(`${s.pad_start(4, \".\")}`);"
    "the string method `pad_start` of 2 arguments (W5 lowers length, slice, char_code_at, index_of, includes and index_of_from; String_methods trim, to_upper_case, to_lower_case, repeat, pad_end, replace_all and split)";
  compiled "const s: string = \"ab\";\nprint_line(`${s.slice(0, 1)} ${s.char_code_at(0)} ${s.index_of(\"b\")} ${s.includes(\"a\")} ${s.length}`);";
  compiled "print_line(`a b`);";
  compiled "const x: number = 1;\nprint_line(`${x}`);";
  refused "const a: i32 = 2;\nprint_line(`${a ** 2}`);" "the operator `**`";
  compiled "const x: i32 = 6;\nprint_line(`${x & 3} ${x >>> 1} ${x << 31}`);";
  compiled "const x: number = 6;\nprint_line(`${x % 3}`);";
  refused "print_line(`${typeof 1}`);" "`typeof`";
  refused "print_line(`${\"10\" < 9}`);" "an order compared between values of kinds that are never equal";
  compiled "print_line(`${\"1\" === 1} ${1 !== \"1\"}`);";
  compiled "print_line(`${\"10\" < \"9\"}`);";
  compiled "const xs: i32[] = [1, 2, 3];\nfor (const v of xs.slice(0, 2)) print_line(`${v}`);";
  refused "const x: number = 1;\nprint_line(`${x ?? 2}`);" "the operator `??`";
  refused "const x: number = 1;\nprint_line(`${x && 2}`);" "`&&` or `||` of values that are not booleans";
  compiled "const x: boolean = true;\nprint_line(`${x && false}`);";
  refused "function f(): number { return 1; }\nfunction g(): void {\n  print_line(`${f}`);\n}\ng();" "kava refused: type: `f` is a template's slot, which converts it to text, but it is a function: pass the value you mean (line 3, column 17)";
  refused "function f(): void { function g(): void { } g(); }\nf();" "a function declared inside a function";
  refused "const t: string = \"abc\";\nconst i = 1.5;\nprint_line(t[i]);" "`t[i]` reads at `i`, which is number, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)`";
  refused "const a: i32[] = [1, 2];\nconst i = 1.5;\nprint_line(`${a[i]}`);" "`a[i]` reads at `i`, which is number, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)`";
  refused "const t: string = \"abc\";\nconst i: i32 = 1;\nprint_line(t[i ** 2]);" "the operator `**`";
  compiled "function g(): void { }\nfunction f(): void { g(); }\nf();";
  compiled "print_line(`${index_of_from(\"a\", \"b\", 0)}`);\nprint_line(`${\"hello\".index_of(\".\") + 1} ${\"ab\".length | 0} ${-\"ab\".length}`);";
  let constants text =
    match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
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
  same "a top-level const of a literal is a constant, negated too"
    (constants "const BASE: i64 = 10000000;\nconst N: i64 = -3;\nconst H: number = 0.5;\nprint_line(`${BASE + N} ${H}`);") "BASE=1e+07,N=-3,H=0.5";
  same "near miss: a let, and a const of an operation, are no constants"
    (constants "let B: i64 = 5;\nconst C: i64 = 2 * 3;\nB = B + C;\nprint_line(`${B} ${C}`);") "";
  let natural_kind text =
    match Program_module.analysed ~file:"pin.kava" ~exports:[] ~keep:[] text with
    | Error why -> why
    | Ok (read, facts, _) -> (
        match List.rev read.compilers_tree.statements with
        | Ast.Expression (Call { arguments = [ Single (Template (_, slots, _)) ]; _ }) :: _ ->
            String.concat ","
              (List.map
                 (fun e -> match Node_kinds.natural facts e with Some Value_kind.Number -> "f64" | Some Integer -> "i64" | Some _ -> "other" | None -> "none")
                 slots)
        | _ -> "no print_line of a template")
  in
  let own_line = "print_line(`${\"ab\".length % 0} ${to_number(\"ab\".index_of(\"x\")) / 2} ${to_number(\"ab\".length) * 1e300} ${-\"ab\".index_of(\"a\")} ${\"ab\".length | 0}`);" in
  same "loose arithmetic of builtin answers" (natural_kind own_line) "f64,f64,f64,f64,i64";
  same "loose code refuses an i64 mixed with a number (Steve 12-20: \"yes, refuse it\")" (natural_kind "print_line(`${process.argv.length + 0.5}`);")
    "kava refused: type: `process.argv.length + 0.5` adds i64 and number, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: convert one (`to_number(process.argv.length)`)";
  same "loose code refuses an i64 division whose answer is a fraction" (natural_kind "print_line(`${process.argv.length / 2}`);")
    "kava refused: type: `process.argv.length / 2` divides i64s, and its answer is a fraction: write `div_trunc(process.argv.length, 2)`, or convert both (`to_number`)";
  let judged = "print_line(`${index_of_from(\"a\", \"b\", 0)}`);\n" in
  same "a bitwise operation of literals is an integer's" (natural_kind (judged ^ "print_line(`${1 << 31} ${~0}`);")) "i64,i64";
  same "near miss: an arithmetic of literals nothing settles has no kind" (natural_kind (judged ^ "print_line(`${2 * 3} ${7}`);")) "none,none";
  same "near miss: a fractional literal nothing settles has no kind (Node_kinds.literal: a number)" (natural_kind (judged ^ "print_line(`${2.5}`);")) "none";
  same "a literal beside an integer is the integer's" (natural_kind (judged ^ "const n: i64 = 4;\nprint_line(`${n + 1} ${1 + n}`);")) "i64,i64";
  same "typed arithmetic keeps its integer" (natural_kind "print_line(`${index_of_from(\"a\", \"b\", 0)}`);\nconst s: string = \"ab\";\nprint_line(`${s.length % 2}`);") "i64";
  refused "print_line(`${~true}`);" "`~` of a value that is not an integer";
  compiled "print_line(`${~1}`);";
  compiled "print_line(`${~-1} ${-1 | 0} ${1 << 31}`);";
  refused "print_line(`${\"7\" | 0}`);" "a bitwise operator of a value that is not an integer";
  refused "print_line(`${Math.floor(1.5) | 0}`);" "a bitwise operator of a value that is not an integer";
  compiled "print_line(`${7 | 0}`);";
  refused "print_line(`${-true}`);" "`-` of a value that is not a number or an integer";
  refused "print_line(`${+\"3\"}`);" "`+` of a value that is not a number or an integer";
  refused "print_line(`${\"3\" - 1}`);" "arithmetic of a value that is not a number or an integer";
  refused "print_line(`${true * true}`);" "arithmetic of a value that is not a number or an integer";
  compiled "print_line(`${\"3\" + 1}`);";
  refused "print_line(`${true && 1}`);" "`&&` or `||` of values that are not booleans";
  refused "print_line(`${true ? \"a\" : 1}`);" "a conditional whose arms are values of different kinds";
  compiled "print_line(`${true ? 2 : 1.5}`);";
  refused "print_line(`${\"abcd\".slice(\"1\", 4)}`);" "`\"abcd\".slice(\"1\", 4)` reads at `\"1\"`, which is string, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)`";
  refused "print_line(`${\"abc\".char_code_at(\"1\")}`);" "`\"abc\".char_code_at(\"1\")` reads at `\"1\"`, which is string, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)`";
  refused "print_line(`${\"abc\".index_of(1)}`);" "`index_of` of a value that is not a string";
  refused "print_line(`${index_of_from(\"abc\", \"b\", \"1\")}`);" "`index_of_from` from a place that is not a number or an integer";
  refused "print_line(`${Math.abs(\"3\")}`);" "`Math.abs` of a value that is not a number or an integer";
  refused "function sq(n: i32): i32 { return n * n; }\nprint_line(`${sq(3, 4)}`);"
    "kava refused: type: `sq` takes 1 parameter, and this call passes 2 arguments: pass exactly one for each parameter (JavaScript would drop the rest) (line 2, column 15)";
  compiled "function sq(n: i32): i32 { return n * n; }\nprint_line(`${sq(3)}`);";
  refused "function f() { return 1; }\nprint_line(`${f()}`);" "a value returned from a function with no result type";
  compiled "function f() { return; }\nf();";
  compiled "let x: number = 1;\nx = 2;\nprint_line(`${x}`);";
  compiled "outer: for (let i: number = 0; i < 2; ++i) { print_line(`${i}`); }";
  refused "const x: i32 = 1;\nblock: { if (x > 0) break block; print_line(`${x}`); }" "a label on a statement that is not a loop";
  compiled "for (let i: number = 0; i < 2; ++i) { print_line(`${i}`); }";
  compiled "let i: number = 0;\nwhile (i < 3) { ++i; switch (i) { case 1: break; } }";
  compiled "const o: { a: number } = { a: 1 };\nprint_line(`${o.a}`);";
  refused "const o: { a: number } = { a: 1 };\nfunction g(): void {\n  print_line(`${o}`);\n}\ng();" "kava refused: type: `o` is a template's slot, which converts it to text, but it is { a: number }, not a number, a boolean or a string: write the field or the text you mean (line 3, column 17)";
  compiled "const o: { a: number, b: string } = { b: \"x\", a: 1 };\no.a += 2;\no.b += \"y\";\nprint_line(`${o.a} ${o.b}`);";
  refused "const xs: number[] = [1];\nfunction g(): void {\n  print_line(`${xs}`);\n}\ng();" "kava refused: type: `xs` is a template's slot, which converts it to text, but it is an array: write `.join(\",\")` of it, or the one item you mean (line 3, column 17)";
  refused "const xs: number[] = [1];\nprint_line(`${xs}`);" "an array, an object, a Map or a Set in a template's slot";
  compiled "const xs: number[] = [1];\nprint_line(`${xs.length}`);";
  refused "function f(xs: number[]): void {\n  print_line(`${xs.pop()}`);\n}\nf([1]);" "kava refused: type: `xs.pop()` is a template's slot, which converts it to text, but it has no proved type: annotate where it comes from with its type (line 2, column 17)";
  refused "const xs: number[] = [1];\nprint_line(`${xs.last_index_of(1)}`);" "the method `last_index_of` of an array (W6 lowers push, length and a string[]'s join; Array_methods slice of both ends, unshift and a boolean[]'s last_index_of of one value)";
  compiled "const xs: number[] = [1];\nprint_line(`${xs.push(2)}`);";
  compiled "const xs: boolean[] = [true];\nprint_line(`${xs[0]}`);";
  compiled "const xs: i64[] = [1];\nconst ys: i64[] = xs;\nprint_line(`${xs === ys} ${xs !== ys}`);";
  compiled "print_line(`${Number(\"1\")}`);";
  compiled "const args: string[] = process.argv;\nprint_line(`${args.length} ${Number(args[0])}`);";
  compiled "print_line(`${String(1)}`);";
  compiled "const n: number = 0.5;\nconst k: i64 = 3;\nprint_line(`${String(n)} ${String(k) === \"3\"}`);";
  refused "print_line(`${String(\"a\")}`);" "`String` of a value that is not a number or an integer";
  refused "print_line(`${String(true)}`);" "`String` of a value that is not a number or an integer";
  refused "print_line(`${Symbol(1)}`);" "a call of anything but a top-level function, Math's methods, to_number, to_i32, to_i64, wrap_i32, div_trunc, div_floor, index_of_from, Number or String of one value, or a string's methods";
  refused "print_line(`${Object}`);" "the global `Object`";
  refused "throw new Error(\"x\");" "throw";
  refused "const e = new Error(\"x\");\nprint_line(`${1}`);" "`new` (classes come at W9)";
  compiled "print_line(`${Math.PI} ${Math.E}`);";
  compiled "const xs: number[] = [1];\nprint_line(`${xs[0]}`);";
  refused "function f(z: number): void {\n  const e = [];\n  e.push(z);\n  print_line(`${e.length}`);\n}\nf(1);"
    "kava refused: type: `e.length` is a template's slot, which converts it to text, but it has no proved type: annotate where it comes from with its type (line 4, column 17)";
  compiled "const z: number = 1;\nconst e: number[] = [];\ne.push(z);\nprint_line(`${e.length}`);";
  compiled "const xs: i32[] = [1];\nxs[1] = 2;\nfor (const x of xs) print_line(`${x}`);";
  refused "print_line(`${null}`);" "null or undefined";
  refused "try { print_line(`${1}`); } catch (e) { }" "try";
  refused "let x;\nx = 1;\nprint_line(`${x}`);" "a declaration with no value";
  compiled "const x: i32 = 1;\nprint_line(`${~x}`);";
  compiled "for (let i: number = 0; i < 2; ++i) { inner: for (;;) { break inner; } }";
  refused "const f = (x: number): number => x;\nprint_line(`${1}`);" "a function value (closures come later)";
  compiled "const s: string = \"ab\";\nfor (const c of s) print_line(`${c}`);";
  check "function f(): void {\n  print_line(`${process.argv.length + 0.5}`);\n}\nf();"
    "kava refused: type: `process.argv.length + 0.5` adds i64 and number, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: convert one (`to_number(process.argv.length)`) (line 2, column 17)";
  check "const xs: string[] = process.argv;\nprint_line(`${xs.length + 0.5}`);"
    "kava refused: type: `xs.length + 0.5` adds i64 and number, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: convert one (`to_number(xs.length)`) (line 2, column 15)";
  check "function f(): void {\n  print_line(`${process.argv.length / 2}`);\n}\nf();"
    "kava refused: type: `process.argv.length / 2` divides i64s, and its answer is a fraction: write `div_trunc(process.argv.length, 2)`, or convert both (`to_number`) (line 2, column 17)";
  check "const xs: string[] = process.argv;\nprint_line(`${xs.length / 2}`);"
    "kava refused: type: `xs.length / 2` divides i64s, and its answer is a fraction: write `div_trunc(xs.length, 2)`, or convert both (`to_number`) (line 2, column 15)";
  compiled "function f(): void { print_line(`${\"abc\".length + 1}`); }\nf();";
  compiled "const s: string = \"abcd\";\nprint_line(`${s.length + 0.5} ${s.index_of(\"d\") / 2}`);";
  compiled "const a: i64 = 9007199254740991;\nconst b: i64 = -9007199254740991;\nprint_line(`${a} ${b}`);";
  let exporting exports text expected =
    incr checks;
    let got = outcome_exporting exports text in
    if got <> expected then begin
      incr failures;
      Printf.printf "FAIL exports=%s %s\n  got      %s\n  expected %s\n" (String.concat "," exports) text got expected
    end
  in
  let f = "function f(a: i64, x: number, xs: number[]): i64 { return a; }\nprint_line(`${1}`);" in
  exporting [ "f" ] f "compiled";
  exporting [ "g" ] f "the export `g`, which names no top-level function";
  exporting [ "f"; "f" ] f "the export `f`, named twice";
  exporting [ "main" ] f "the export `main`, a name the module's own exports take";
  exporting [ "heap" ] f "the export `heap`, a name the module's own exports take";
  let crossing what name = Printf.sprintf "%s crossing the export `%s` (a page passes and reads numbers, integers and arrays of number or i32)" what name in
  exporting [ "s" ] "function s(): string { return \"a\"; }\nprint_line(`${1}`);" (crossing "a string" "s");
  exporting [ "b" ] "function b(x: boolean): number { return 1; }\nprint_line(`${1}`);" (crossing "a boolean" "b");
  exporting [ "v" ] "function v(x: number): boolean[] { return [true]; }\nprint_line(`${1}`);" (crossing "an array of boolean" "v");
  exporting [ "v" ] "function v(xs: i64[]): number { return 1; }\nprint_line(`${1}`);" (crossing "an array of i64" "v");
  exporting [ "v" ] "function v(xs: string[]): number { return 1; }\nprint_line(`${1}`);" (crossing "an array of string" "v");
  exporting [ "v" ] "type P = { a: number };\nfunction v(p: P): number { return p.a; }\nprint_line(`${1}`);" (crossing "an object" "v");
  exporting [ "v" ] "type P = { a: number };\nfunction v(x: number): P { return { a: x }; }\nprint_line(`${1}`);" (crossing "an object" "v");
  exporting [ "v" ] "function v(xs: i32[]): number[] { return [1]; }\nprint_line(`${1}`);" "compiled";
  exporting [ "v" ] "function v(x: number): void { }\nprint_line(`${1}`);" "compiled";
  let argv = "function v(x: number): void { }\nconst args: string[] = process.argv;\nprint_line(`${args.length}`);" in
  exporting [ "v" ] argv "process.argv in a module with exports (a page passes no arguments)";
  exporting [] argv "compiled";
  let imports exports =
    match Program_module.compiled ~file:"pin.kava" ~exports ~keep:[] ~free_body:Listing "function v(x: number): void { }\nprint_line(`${1}`);" with
    | Compiled { wasm; _ } -> String.concat "," (List.map (fun (i : Wasm_backend.Wasm_module.function_import) -> i.name) wasm.function_imports)
    | _ -> "not compiled"
  in
  same "imports with exports" (imports [ "v" ]) "fd_write,proc_exit";
  same "imports with none" (imports []) "fd_write,proc_exit,args_sizes_get,args_get";
  let globals exports text =
    match Program_module.compiled ~file:"pin.kava" ~exports ~keep:[] ~free_body:Listing text with
    | Compiled { wasm; _ } -> string_of_int (List.length wasm.globals)
    | _ -> "not compiled"
  in
  let two = "let s: string = \"\";\nlet n: i32 = 0;\nfunction v(x: number): number { return x + n; }\nfor (let i: i32 = 0; i < 3; ++i) s = s + \"ab\";\nprint_line(`${s.length} ${v(1)}`);" in
  same "top-level bindings a function names, as globals" (globals [] two) "3";
  same "top-level bindings in a module with exports, as globals" (globals [ "v" ] two) "4";
  compiled "const xs: number[] = [2, 1];\nxs.sort((a, b) => a - b);\nprint_line(`${xs.length}`);";
  refused "const xs: number[] = [2, 1];\nconst ys: number[] = xs.sort((a, b) => a - b);\nprint_line(`${ys.length}`);"
    "a sort used as a value, or one whose comparator is not written at its call (kava sorts in a statement of its own, `xs.sort((a, b) => ...);`)";
  compiled "function f(k: number): void {\n  const xs: number[] = [2, k];\n  xs.sort((a, b) => a - b);\n  print_line(`${xs.length}`);\n}\nf(1);";
  refused "function f(k: number): void {\n  const xs: number[] = [2, 1];\n  xs.sort((a, b) => a - b + k);\n  print_line(`${xs.length}`);\n}\nf(1);"
    "a sort's comparator that names a variable outside it (a local of the function, block or loop around its sort) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  print_line(`${a}`);\n  return a - b;\n});\nprint_line(`${xs.length}`);"
    "a sort's comparator that prints (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "const ws: string[] = [\"b\", \"a\"];\nws.sort((a, b) => (a < b ? -1 : 1));\nprint_line(`${ws.length}`);";
  refused "const ws: string[] = [\"b\", \"a\"];\nws.sort((a, b) => (a + \"x\" < b + \"x\" ? -1 : 1));\nprint_line(`${ws.length}`);"
    "a sort's comparator that joins strings (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "type P = { n: number };\nconst ps: P[] = [{ n: 2 }, { n: 1 }];\nps.sort((a, b) => {\n  a.n = 0;\n  return a.n - b.n;\n});\nprint_line(`${ps.length}`);"
    "a sort's comparator that writes something but its own locals (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "function g(a: number): number {\n  let t: number = a;\n  t = t + 1;\n  return t;\n}\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => g(a) - g(b));\nprint_line(`${xs.length}`);";
  refused "let total: number = 0;\nfunction g(a: number): number {\n  total = total + 1;\n  return a;\n}\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => g(a) - b);\nprint_line(`${xs.length} ${total}`);"
    "a sort's comparator that writes something but its own locals (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const shift: number[] = [1];\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => a - b + to_number(shift.length));\nprint_line(`${xs.length}`);"
    "a sort's comparator that names the top-level array or record `shift` (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  compiled "const shift: number = 1;\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => a - b + shift);\nprint_line(`${xs.length}`);";
  refused "const rows: number[][] = [[2], [1]];\nfunction h(r: number[]): number {\n  r.sort((p, q) => p - q);\n  return r[0];\n}\nrows.sort((a, b) => h(a) - h(b));\nprint_line(`${rows.length}`);"
    "a sort's comparator that sorts (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => `${a}` < `${b}` ? -1 : 1);\nprint_line(`${xs.length}`);"
    "a sort's comparator that writes a template (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  refused "const bs: boolean[] = [true, false];\nbs.sort((a, b) => (a ? 1 : 0) - (b ? 1 : 0));\nprint_line(`${bs.length}`);"
    "a sort of anything but an array of numbers, integers, strings, arrays or objects";
  compiled "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const d: number = a - b;\n  return d;\n});\nprint_line(`${xs.length}`);";
  same "a comparator's object literal is refused at its `{`"
    (match
       Program_module.compiled ~file:"pin.kava" ~exports:[] ~keep:[] ~free_body:Listing
         "type P = { n: number };\nconst xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const p: P = { n: a };\n  return p.n - b;\n});\nprint_line(`${xs.length}`);"
     with
     | Lowering_refused { what; position = Some at; _ } -> Printf.sprintf "%s (line %d, column %d)" what at.line at.column
     | Lowering_refused { what; position = None; _ } -> what ^ " (no place)"
     | Compiled _ -> "compiled"
     | Kava_refused why -> "kava refused: " ^ why)
    "a sort's comparator that writes an object (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals) (line 4, column 16)";
  refused "const xs: number[] = [2, 1];\nxs.sort((a, b) => {\n  const m: Map<string, i32> = new Map();\n  m.set(\"k\", 1);\n  return a - b;\n});\nprint_line(`${xs.length}`);"
    "a sort's comparator that calls `new` (it allocates) (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)";
  List.iter
    (fun (key, remade) -> same ("Text_methods.is_remade " ^ key) (string_of_bool (Text_methods.is_remade key)) (string_of_bool remade))
    [ ("trim", true); ("to_upper_case", true); ("to_lower_case", true); ("repeat", true); ("pad_end", true); ("replace_all", true); ("pad_start", true); ("at", true);
      ("char_at", true); ("split", false); ("slice", false); ("index_of", false); ("char_code_at", false); ("code_point_at", false) ];
  same "every string method wasm makes a fresh string with is remade"
    (string_of_bool (List.for_all (fun key -> Text_methods.is_remade key) (List.filter (fun key -> key <> "split") Wasm_backend.String_methods.keys)))
    "true";
  finish "WASM LOWERING"
