(* If_conversion (lowering_facts/if_conversion.ml), with wasm's budget, seen
   through what wasm writes: each converted shape
   beside its near miss that must stay a branch, held by the instructions
   of the plant's function f: its selects, its ifs and the test's own
   widenings (a near miss's trap check adds its own if and i32.or). Then
   [planned] itself under a budget other than wasm's (every truth light, as
   x86's will be), beside wasm's, so the neutral rule is held to its
   parameter (docs/X86.md's owed test). The runs (NaN, -0 and mixed arms, a guard whose right side
   would trap, a test that traps) are oracles/wasm/extra's if-conversion
   plants. Its line: `LOWERING FACTS IF CONVERSION: N of N cases`. *)

open Wasm_backend
open Wasm_lowering

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

(* What f's body holds: its selects, its ifs, its i64.extend_i32_u, its
   f64.convert_i32_u, its i32.eqz and its i32.and and i32.or. *)
let shape text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled c -> (
      match List.find_opt (fun (code : Wasm_module.code) -> code.code_name = Some "f") c.wasm.codes with
      | None -> "no f"
      | Some code ->
          let count p = Array.fold_left (fun n i -> if p i then n + 1 else n) 0 code.body in
          let numeric op = count (fun (i : Wasm_instr.t) -> i = Numeric op) in
          Printf.sprintf "select %d, if %d, extend %d, convert %d, eqz %d, and %d, or %d"
            (count (fun (i : Wasm_instr.t) -> i = Select))
            (count (fun (i : Wasm_instr.t) -> match i with If _ -> true | _ -> false))
            (numeric Numeric_op.I64_extend_i32_u) (numeric Numeric_op.F64_convert_i32_u) (numeric Numeric_op.I32_eqz)
            (numeric Numeric_op.I32_and) (numeric Numeric_op.I32_or))
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> r.what

(* f of [answer] holding [body], over a boolean, integers, numbers, an
   array, a string and a boolean array, called once and printed. *)
let plant ?(before = "") answer body =
  before ^ "function g(): i64 { console.log(\"g\"); return 7; }\n"
  ^ "function f(t: boolean, x: i64, y: i64, a: number, b: number, xs: i64[], s: string, bs: boolean[]): " ^ answer ^ " {\n" ^ body ^ "\n}\n"
  ^ "function main(): void { console.log(f(xs0() > 1, 3, 4, 1.5, 2.5, [1, 9, 4], \"a\", [true, false])); }\n"
  ^ "function xs0(): i64 { return 2; }\nmain();"

(* The plan If_conversion.planned gives the first logical of [text] under a
   budget of [light_truths], read from the tree alone (no backend writes
   it), so the neutral rule is held to its parameter. *)
let planned_with ~light_truths text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Error why -> "stopped: " ^ why
  | Ok (read, facts, _) -> (
      let graph = Lowering_facts.Call_graph.of_program facts read.compilers_tree in
      let arrays = Lowering_facts.Constant_arrays.of_program facts graph read.compilers_tree.statements in
      let ranges = Lowering_facts.Range_facts.of_program facts ~arrays read.compilers_tree.statements in
      let products = Lowering_facts.Small_products.of_statements ranges read.compilers_tree.statements in
      let census =
        Lowering_facts.Trap_census.census_of_traps
          ~messages:(Middle.Trap_texts.messages ~file:"plant.kava" read.typed.ruled.owned.reader.tokens)
          ~products ~ranges read.program_traps
      in
      let found = ref None in
      Middle.Tree_nodes.iter
        (function Middle.Tree_nodes.An_expression (Ast.Logical _ as e) when !found = None -> found := Some e | _ -> ())
        read.compilers_tree.statements;
      match !found with
      | None -> "no logical"
      | Some e -> (
          match
            Lowering_facts.If_conversion.planned facts census ~budget:{ light_truths; guarded_reads = true } ~constant_kind:(fun _ -> None)
              ~is_proved_read:(fun _ -> false) ~kind:Lowering_facts.Value_kind.Boolean e
          with
          | Branch -> "Branch"
          | Integer_of_test _ -> "Integer_of_test"
          | Selected -> "Selected"
          | Combined -> "Combined"
          | Guarded_read -> "Guarded_read"))

(* b && !n, n a number: its truth is light only where the budget says. *)
let logical_plant =
  "function f(b: boolean, n: number): boolean { return b && !n; }\nfunction main(): void { console.log(f(true, 0.5)); }\nmain();"

let none = "select 0, if 0, extend 0, convert 0, eqz 0, and 0, or 0"

let () =
  check "two locals: a select"
    (shape (plant "i64" "return t ? x : y;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: an arm calls: a branch"
    (shape (plant "i64" "return t ? g() : y;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: an arm reads an item (its bounds check): a branch"
    (shape (plant "i64" "return t ? xs[5] : y;")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "an integer's 1 and 0: the test widened"
    (shape (plant "i64" "return x >= y ? 1 : 0;")) "select 0, if 0, extend 1, convert 0, eqz 0, and 0, or 0";
  check "an integer's 0 and 1: the test negated, widened"
    (shape (plant "i64" "return x >= y ? 0 : 1;")) "select 0, if 0, extend 1, convert 0, eqz 1, and 0, or 0";
  check "a number's 1 and 0: the test converted"
    (shape (plant "number" "return a < b ? 1 : 0;")) "select 0, if 0, extend 0, convert 1, eqz 0, and 0, or 0";
  check "a boolean's true and false: the test itself"
    (shape (plant "boolean" "return x < y ? true : false;")) none;
  check "near miss: 2 and 0 are no test's: a select"
    (shape (plant "i64" "return x >= y ? 2 : 0;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: an integer sum (its overflow check): a branch"
    (shape (plant "i64" "return t ? x + 1 : 0;")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a sum Range_facts proves (its check elided, Trap_census.is_written): a select"
    (shape (plant "i64" "const c: i64 = 5; return t ? c + 1 : y;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "an i64's negation (its check elided, Trap_census.is_written): a select"
    (shape (plant "i64" "return t ? -x : 0;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: an i32's negation (its check): a branch"
    (shape (plant ~before:"function h(k: i32, t: boolean): i32 { return t ? -k : 0; }\n" "i64" "return toI64(h(2, t));")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: a sum inside a product (the inner check): a branch"
    (shape (plant "i64" "return t ? (x + y) * 2 : 0;")) "select 0, if 3, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a product of numbers: a select"
    (shape (plant "number" "return t ? a * 2.5 : b;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a product Small_products bounds (its check elided): a select"
    (shape (plant ~before:"const BASE: i64 = 10000000;\n" "i64" "let c: i64 = 0; c = t ? 1 : 0; return t ? c * BASE : y;"))
    "select 1, if 0, extend 1, convert 0, eqz 0, and 0, or 0";
  check "an integer beside a number: a select, the integer widened"
    (shape (plant "i64" "console.log(t ? x : 0.5); return 0;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a comparison and false: a select of booleans"
    (shape (plant "boolean" "return t ? x < y : false;")) "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: strings: a branch"
    (shape (plant "string" "return t ? s : \"b\";")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: past the instruction budget: a branch"
    (shape (plant "number" "return t ? a * b * a * b - a : 0;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "an inlined copy's constant parameter as an arm: a select in f"
    (shape (plant ~before:"function h(k: i64, z: i64): i64 { return z > 3 ? k : z; }\n" "i64" "return h(5, x);"))
    "select 1, if 0, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: a division (another lane's): a branch"
    (shape (plant "number" "return t ? a / b : 0;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "&& of a light right side: i32.and"
    (shape (plant "boolean" "return t && x === 0;")) "select 0, if 0, extend 0, convert 0, eqz 0, and 1, or 0";
  check "|| of a light right side: i32.or"
    (shape (plant "boolean" "return t || x < y;")) "select 0, if 0, extend 0, convert 0, eqz 0, and 0, or 1";
  check "&& of a boolean item at a literal index: the guarded read"
    (shape (plant "boolean" "return t && bs[1];")) "select 1, if 1, extend 0, convert 0, eqz 0, and 2, or 0";
  check "near miss: && whose right side calls: a branch"
    (shape (plant "boolean" "return t && g() > 1;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: && whose right side compares strings (a runtime call): a branch"
    (shape (plant "boolean" "return t && s === \"a\";")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: && whose right side's remainder could trap: a branch"
    (shape (plant "boolean" "return y !== 0 && x % y === 0;")) "select 0, if 3, extend 0, convert 0, eqz 0, and 0, or 0";
  check "|| on a boolean item, its right side light: i32.or after the item's check"
    (shape (plant "boolean" "return bs[0] || x < y;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 1";
  check "nested: a || b && c, its right side a logical: a branch outside, i32.and inside"
    (shape (plant "boolean" "return t || x < y && y < 9;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 1, or 0";
  check "! of an integer as an arm: a select"
    (shape (plant "boolean" "return t ? !x : false;")) "select 1, if 0, extend 0, convert 0, eqz 1, and 0, or 0";
  check "near miss: ! of a number (its truth past the budget): a branch"
    (shape (plant "boolean" "return t && !a;")) "select 0, if 1, extend 0, convert 0, eqz 1, and 1, or 0";
  check "near miss: a bitwise arm (not light: it lowers past the budget): a branch"
    (shape (plant "i32" "const p: i32 = 3; const q: i32 = 5; return t ? p & q : 0;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 1, or 0";
  check "near miss: a logical's right side past the budget: rewound into a branch"
    (shape (plant "boolean" "return t && a * b * a * b - a > 0;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a record's field || a light right side: i32.or"
    (shape (plant ~before:"type Cell = { on: boolean, size: i64 };\n" "boolean" "const c: Cell = { on: t, size: x }; return c.on || x > 1;")) "select 0, if 0, extend 0, convert 0, eqz 0, and 0, or 1";
  check "&& of a boolean item at a local index: the guarded read (one if, its cold trap; the address a select)"
    (shape (plant "boolean" "return t && bs[x];")) "select 1, if 1, extend 0, convert 0, eqz 0, and 2, or 0";
  check "near miss: || of a boolean item: a branch"
    (shape (plant "boolean" "return t || bs[x];")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: && of an item at a computed index: a branch"
    (shape (plant "boolean" "return t && bs[x + 1];")) "select 0, if 3, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: && of an integer item: a branch"
    (shape (plant "boolean" "return t && xs[x] > 0;")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "if (c) y++, y a parameter: y + c, the step's check"
    (shape (plant "i64" "if (t) y++; return y;")) "select 0, if 1, extend 1, convert 0, eqz 0, and 0, or 0";
  check "near miss: if (c) y++ with an else: a branch"
    (shape (plant "i64" "if (t) y++; else x++; return y;")) "select 0, if 3, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: if (c) { y++ } in a block: a branch"
    (shape (plant "i64" "if (t) { y++; } return y;")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "if (c) y++, c a call: c first, then y + c"
    (shape (plant "i64" "if (g() > 1) y++; return y;")) "select 0, if 1, extend 1, convert 0, eqz 0, and 0, or 0";
  check "if (c) y++, c reading an item (its check): y + c"
    (shape (plant "i64" "if (bs[x]) y++; return y;")) "select 0, if 2, extend 1, convert 0, eqz 0, and 0, or 0";
  check "near miss: if (c) z++, z a number: a branch"
    (shape (plant "i64" "let z: number = -0; if (t) z++; console.log(z); return y;")) "select 0, if 1, extend 0, convert 0, eqz 0, and 0, or 0";
  check "near miss: if (c) total++, total a top-level binding: a branch"
    (shape (plant ~before:"let total: i64 = 0;\n" "i64" "if (t) total++; return total;")) "select 0, if 2, extend 0, convert 0, eqz 0, and 0, or 0";
  check "a budget with every truth light (x86's kind of budget): b && !n Combined"
    (planned_with ~light_truths:(fun _ -> true) logical_plant) "Combined";
  check "near miss: wasm's budget, a number's truth not light: b && !n a Branch"
    (planned_with ~light_truths:Converted_spans.budget.light_truths logical_plant) "Branch";
  Printf.printf "LOWERING FACTS IF CONVERSION: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
