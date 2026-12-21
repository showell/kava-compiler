open Harness

open Middle

let typed text = Kava_program.typed ~file:"pin.kava" text

let outcome text =
  match typed text with
  | Error (refusal : Refusal.t) -> Printf.sprintf "kava: %s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column
  | Ok _ -> "ok"

let traps text = match typed text with Ok typed -> typed.proved.traps | Error refusal -> failwith ("a pin refused: " ^ refusal.why)

let trap_at line column (operation : Trap.operation) (trap : Trap.t) = trap.position.line = line && trap.position.column = column && trap.operation = operation

let i32_past = "`3000000000` is out of i32's range, from -2147483648 to 2147483647: type it `i64`"

let functions names = String.concat "" (List.map (fun name -> Printf.sprintf "function %s(n: i32): i32 {\n  return n;\n}\n" name) names)

let () =
  let program fields = functions [ "g" ] ^ "const p: { x: i32 } = { " ^ fields ^ " };\nprint_line(`${p.x}`);\n" in
  same "a field the record lacks refuses before a later field's argument" (outcome (program "y: 1, x: g(\"s\")"))
    "kava: type: this object has a field `y`, which `{ x: i32 }` lacks: drop it, or add it to the type (line 4, column 7)";
  same "near miss: with no `y`, the argument refuses"
    (outcome (program "x: g(\"s\")"))
    "kava: type: `\"s\"` is string, and `g`'s parameter `n` is i32: type `g`'s parameter `n` as `string` (line 4, column 29)"

let () =
  let program literal = functions [ "g" ] ^ "const x: i32 = g(" ^ literal ^ ");\nprint_line(`${x}`);\n" in
  same "a literal in a call in a declarator is refused at the call" (outcome (program "3000000000")) ("kava: type: " ^ i32_past ^ " (line 4, column 17)");
  same "near miss: in range, read" (outcome (program "2000000000")) "ok";
  same "near miss: the literal out of the call is refused at its declarator"
    (outcome (functions [ "g" ] ^ "const x: i32 = 3000000000;\nprint_line(`${g(x)}`);\n")) ("kava: type: " ^ i32_past ^ " (line 4, column 7)")

let () =
  let left literal = functions [ "f"; "g" ] ^ "const n: i32 = 1;\nconst x: i32 = " ^ literal ^ " + f(g(n));\nprint_line(`${x}`);\n" in
  same "a left literal is refused where the right operand's last call left `here`" (outcome (left "3000000000")) ("kava: type: " ^ i32_past ^ " (line 8, column 32)");
  same "near miss: in range, read" (outcome (left "2000000000")) "ok";
  same "near miss: a sibling with no call leaves `here` at the operator"
    (outcome (functions [ "f"; "g" ] ^ "const n: i32 = 1;\nconst x: i32 = 3000000000 + n;\nprint_line(`${x}`);\n")) ("kava: type: " ^ i32_past ^ " (line 8, column 27)");
  let right literal = functions [ "h" ] ^ "const n: i32 = 1;\nconst y: i32 = h(n + " ^ literal ^ ");\nprint_line(`${y}`);\n" in
  same "a right literal inside a call is refused at its operator" (outcome (right "3000000000")) ("kava: type: " ^ i32_past ^ " (line 5, column 20)");
  same "near miss: in range, read" (outcome (right "2000000000")) "ok";
  same "near miss: the literal out of the call, settled after it, is refused at the call's `(`"
    (outcome (functions [ "h" ] ^ "const n: i32 = 1;\nconst y: i32 = h(n) + 3000000000;\nprint_line(`${y}`);\n")) ("kava: type: " ^ i32_past ^ " (line 5, column 17)")

let () =
  let program sum = functions [ "f" ] ^ "const n: i32 = 1;\nconst c: boolean = true;\nconst x: i32 = " ^ sum ^ ";\nprint_line(`${x}`);\n" in
  same "a ternary whose test moves nothing: its literal is refused where its other arm's walk left `here`"
    (outcome (program "f(n) + (c ? 3000000000 : -1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 41)");
  same "near miss: an arm that moves nothing leaves `here` at the left operand's call"
    (outcome (program "f(n) + (c ? 3000000000 : 1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 17)");
  same "near miss: a test that moves `here` is replayed: the literal is refused at its `>`"
    (outcome (program "f(n) + (n > 0 ? 3000000000 : -1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 26)")

let () =
  let program tail = "class C {\n  v: i32 = 0;\n}\nfunction mk(n: i32): C {\n  return new C();\n}\nconst a: C = new C();\n" ^ tail in
  let missing text column = Printf.sprintf "kava: type: `%s`: class `C` has no method `nosuch`: declare it among its members (line 8, column %d)" text column in
  same "a method of a placeless receiver is refused where the receiver's call left `here`"
    (outcome (program "print_line(`${(true ? a : mk(1)).nosuch()}`);\n")) (missing "(true ? a : mk(1)).nosuch()" 29);
  same "near miss: a receiver that moves nothing leaves `here` at the call"
    (outcome (program "print_line(`${(true ? a : a).nosuch()}`);\n")) (missing "(true ? a : a).nosuch()" 36);
  let keys text column = Printf.sprintf "kava: type: `%s`: class `C` has no method `keys`: declare it among its members (line 8, column %d)" text column in
  same "a loop's `keys()` of a placeless receiver: the same place"
    (outcome (program "for (const x of (true ? a : mk(1)).keys()) {\n  print_line(`${x}`);\n}\n")) (keys "(true ? a : mk(1)).keys()" 31);
  same "near miss: its receiver moving nothing, at the call"
    (outcome (program "for (const x of (true ? a : a).keys()) {\n  print_line(`${x}`);\n}\n")) (keys "(true ? a : a).keys()" 36);
  same "a field read of a placeless receiver: the same place"
    (outcome (program "print_line(`${(true ? a : mk(1)).w}`);\n"))
    "kava: type: `(true ? a : mk(1)).w`: class `C` declares no field `w`: declare it among `C`'s members: `w: <its type> = <a literal>;` (line 8, column 29)"

let () =
  let program write = "const rs: { f: i32 }[] = [{ f: 1 }];\nlet i: i32 = 3;\n" ^ write ^ ";\nprint_line(`${rs.length}`);\n" in
  check "`rs[i].f = 2` keeps its item read's trap" (List.exists (trap_at 3 3 (Item_trap Indexed)) (traps (program "rs[i].f = 2")));
  let combined = traps (program "rs[i].f += 2") in
  check "near miss: `rs[i].f += 2` keeps it once, and its compound trap"
    (List.length (List.filter (trap_at 3 3 (Item_trap Indexed)) combined) = 1 && List.exists (trap_at 3 1 (Integer_trap (Compound Add_assign, I32))) combined);
  let object_program declaration =
    "function at(xs: { x: i32 }[], i: i32): { x: i32 } {\n  return xs[i];\n}\nconst pair: { x: i32 }[] = [{ x: 1 }];\n" ^ declaration
    ^ "\nat(pair, s).x = 9;\nprint_line(`${pair.length}`);\n"
  in
  same "a refusal inside the written object is kept" (outcome (object_program "const s: string = \"a\";"))
    "kava: type: `s` is string, and `at`'s parameter `i` is i32: type `at`'s parameter `i` as `string` (line 6, column 10)";
  same "near miss: an i32 index, read" (outcome (object_program "const s: i32 = 0;")) "ok"

let () =
  let program sum = "function f(i: i32): i32 {\n  return " ^ sum ^ ";\n}\nprint_line(`${f(3)}`);\n" in
  let met = traps (program "1 + (i % 2 === 0 ? 1 : 0)") in
  check "a remainder in a ternary's test beside a literal traps once" (List.length (List.filter (trap_at 2 17 (Integer_trap (Remainder, I32))) met) = 1);
  check "near miss: the sum's own overflow trap is there too" (List.exists (fun (trap : Trap.t) -> trap.operation = Integer_trap (Overflow, I32)) met)

let words text =
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  (match typed text with Ok _ -> () | Error refusal -> failwith ("a growth program refused: " ^ refusal.why));
  (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)

let linear name make =
  let small = words (make 500) and large = words (make 2000) in
  let ratio = large /. small in
  Printf.printf "%s: words at 2000 terms / at 500: %.2f\n" name ratio;
  check (Printf.sprintf "%s grows linearly (words at 2000 terms / at 500: %.2f; linear 4, quadratic 16, bound 8)" name ratio) (ratio < 8.0)

let () =
  let sum count = "const x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "1")) ^ ";\nprint_line(`${x}`);\n" in
  linear "settle: a sum of integer literals" sum;
  let ternaries count = "const c: boolean = true;\nconst x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "(c ? 1 : 2)")) ^ ";\nprint_line(`${x}`);\n" in
  linear "settle's table: a sum of literal ternaries" ternaries;
  let near count = "const x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "1")) ^ ";\n" in
  check "near miss: a sum's words grow with its terms" (words (near 2000) > words (near 500))

let typing_words text =
  let ok = function Ok v -> v | Error (refusal : Refusal.t) -> failwith ("a growth program refused: " ^ refusal.why) in
  let ruled = ok (Kava_program.ruled ~file:"pin.kava" text) in
  let { Kava_program.reader; tree; bindings; _ } = ruled.owned in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  ignore (ok (Typing.proved_program reader tree ~written_methods:bindings.written_methods));
  (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)

let () =
  let wide n =
    let fields = String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: string" i)) in
    let values = String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: \"a\"" i)) in
    let callers = String.concat "" (List.init n (fun i -> Printf.sprintf "function g%d(r: R): i64 { return h(r); }\n" i)) in
    let calls = String.concat "" (List.init n (fun i -> Printf.sprintf "u = u + g%d(o);\n" i)) in
    Printf.sprintf "type R = { %s };\nfunction h(r: R): i64 { return r.f0.length; }\n%sconst o: R = { %s };\nlet u: i64 = 0;\n%sprint_line(`${u}`);\n" fields callers values calls
  in
  let ratio = typing_words (wide 400) /. typing_words (wide 100) in
  Printf.printf "a wide record: typing's words at 400 fields / at 100: %.2f\n" ratio;
  check (Printf.sprintf "a wide record is typed in linear words (at 400 fields / at 100: %.2f; linear 4, quadratic 16, bound 8)" ratio) (ratio < 8.0)

let place_steps text =
  let before = Typing_walk.place_steps_taken () in
  (match typed text with Ok _ -> () | Error refusal -> failwith ("a growth program refused: " ^ refusal.why));
  Typing_walk.place_steps_taken () - before

let () =
  let joined count =
    "const k: i32 = 1;\nconst s = \"a\";\nconst b = " ^ String.concat " || " (List.init count (fun _ -> "s.length < 2")) ^ ";\nprint_line(`${b} ${k}`);\n"
  in
  let small = place_steps (joined 500) and large = place_steps (joined 2000) in
  Printf.printf "an `||` chain: place steps at 2000 terms / at 500: %d / %d\n" large small;
  check "an `||` chain finds no place per level (place steps at 2000 terms at most 8 times those at 500)" (large <= 8 * max 1 small);
  let held count = "function f(n: i32): i32 {\n  return n;\n}\nconst n: i32 = 1;\nprint_line(`" ^ String.concat " " (List.init count (fun _ -> "${f(n)}")) ^ "`);\n" in
  let small = place_steps (held 500) and large = place_steps (held 2000) in
  check (Printf.sprintf "near miss: a template's slots held find their places, linearly (%d at 500, %d at 2000)" small large) (small > 0 && large > small && large <= 8 * small)

let () =
  let program declared call = declared ^ "const p: i32 = " ^ call ^ ";\nprint_line(`${p}`);\n" in
  let i32s = "const a: i32 = 65536;\nconst b: i32 = 32768;\n" in
  same "two i32s give an i32" (outcome (program i32s "Math.imul(a, b)")) "ok";
  same "integer literals settle to i32" (outcome (program i32s "Math.imul(a, -3)")) "ok";
  same "a literal past i32's range is refused" (outcome (program i32s "Math.imul(a, 3000000000)")) ("kava: type: " ^ i32_past ^ " (line 3, column 25)");
  same "near miss: a number argument converted"
    (outcome (program (i32s ^ "const x: number = 2;\n") "Math.imul(toI32(x), b)")) "ok";
  same "a number argument is refused, naming toI32"
    (outcome (program (i32s ^ "const x: number = 2;\n") "Math.imul(x, b)"))
    "kava: type: `Math.imul(x, b)` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 4, column 25)";
  same "near miss: an i64 argument converted"
    (outcome (program (i32s ^ "const n: i64 = 5;\n") "Math.imul(toI32(n), b)")) "ok";
  same "an i64 argument is refused, naming toI32"
    (outcome (program (i32s ^ "const n: i64 = 5;\n") "Math.imul(n, b)"))
    "kava: type: `Math.imul(n, b)` takes i32s, and its operands are i64: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 4, column 25)";
  same "one argument is refused" (outcome (program i32s "Math.imul(a)"))
    "kava: arity: `Math.imul` takes exactly 2 arguments, and is given 1: pass exactly those (line 3, column 25)";
  same "near miss: untyped, Math.imul stays JavaScript's" (outcome "const x = 2.5;\nprint_line(`${Math.imul(x, 3)}`);\n") "ok"

let () =
  let body first second = "function f(): i32 {\n  " ^ first ^ "\n  " ^ second ^ "\n  return a;\n}\nprint_line(`${f()}`);\n" in
  same "a body's read of a const declared below it is refused"
    (outcome (body "const a: i32 = b + 1;" "const b: i32 = 2;"))
    "kava: type: `b` is declared at line 3; JavaScript throws if it's read before then: move the declaration up (line 2, column 18)";
  same "near miss: declared above the read" (outcome (body "const b: i32 = 2;" "const a: i32 = b + 1;")) "ok";
  same "a read in a block of the body, before the body's declaration, is refused"
    (outcome "function f(): i32 {\n  if (true) {\n    const a: i32 = b + 1;\n    return a;\n  }\n  const b: i32 = 2;\n  return b;\n}\nprint_line(`${f()}`);\n")
    "kava: type: `b` is declared at line 6; JavaScript throws if it's read before then: move the declaration up (line 3, column 20)";
  same "near miss: a body may read a top-level const declared below the function"
    (outcome "function f(): i32 {\n  return b + 1;\n}\nconst b: i32 = 2;\nprint_line(`${f()}`);\n") "ok"

let () =
  same "`>>>` of a number is refused, naming toI32" (outcome "const a: number = 1.5;\nprint_line(`${a >>> 0}`);\n")
    "kava: type: `a >>> 0` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 2, column 15)";
  same "near miss: the number converted" (outcome "const a: number = 1.5;\nprint_line(`${toI32(a) >>> 0}`);\n") "ok";
  same "`>>>` of an i64 is refused, naming toI32" (outcome "const n: i64 = 5;\nprint_line(`${n >>> 0}`);\n")
    "kava: type: `n >>> 0` takes i32s, and its operands are i64: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 2, column 15)";
  same "`>>>` of an i32 gives an i64" (outcome "const a: i32 = 3;\nconst u: i64 = a >>> 0;\nprint_line(`${u}`);\n") "ok";
  same "near miss: so it fits no i32 place"
    (outcome "const a: i32 = 3;\nconst u: i32 = a >>> 0;\nprint_line(`${u}`);\n")
    "kava: type: `a >>> 0` is i64, and `u` is i32: an i64 may be past an i32's range: write `toI32(a >>> 0)`, which traps when it is (line 2, column 16)";
  same "near miss: untyped, `>>>` stays JavaScript's" (outcome "const a = 1.5;\nprint_line(`${a >>> 0}`);\n") "ok"

let () =
  let program tail = "type Count = i32;\nclass C {\n  n: Count = 0;\n}\nconst c: C = new C();\n" ^ tail in
  same "an aliased field is written and read as its type" (outcome (program "c.n = 5;\nconst k: i32 = c.n;\nprint_line(`${k}`);\n")) "ok";
  same "a write of another type to an aliased field is refused, naming the alias's type"
    (outcome (program "c.n = \"s\";\nprint_line(`${c.n}`);\n"))
    "kava: type: `\"s\"` is string, and `c.n` is i32: type `c.n` as `string` (line 6, column 1)";
  same "a read of an aliased field into another type is refused"
    (outcome (program "const s: string = c.n;\nprint_line(`${s}`);\n"))
    "kava: type: `c.n` is i32, and `s` is string: type `s` as `i32` (line 6, column 19)";
  same "an aliased field's value of another type is refused, naming the alias's type"
    (outcome "type Count = i32;\nclass C {\n  n: Count = \"s\";\n}\nconst c: C = new C();\nprint_line(`${c.n}`);\n")
    "kava: type: `C`'s field `n` is given `\"s\"`, and a declared field's value is a literal of its type: write `n: i32 = <a literal>;` and set `this.n = \"s\"` in the constructor (line 3, column 3)"

let () =
  let program key = "type Name = string;\nconst s: Set<" ^ key ^ "> = new Set();\ns.add(\"a\");\nprint_line(`${s.has(\"a\")}`);\n" in
  same "an alias as a Set's item is refused: write the key type out" (outcome (program "Name"))
    "kava: a Map's key or a Set's item is `string`, `i32` or `i64` written out, not a name (`Name`), even one that aliases a string: write the type itself, or key an object by a string or an integer id (line 2, column 14)";
  same "near miss: the key type written out is read" (outcome (program "string")) "ok"

let () =
  let set_of item added = "const s: Set<" ^ item ^ "> = new Set();\ns.add(" ^ added ^ ");\nprint_line(`${s.has(" ^ added ^ ")}`);\n" in
  same "a number literal in a Set<string> is refused: convert it" (outcome (set_of "string" "3.5"))
    "kava: type: `3.5` is number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(3.5)` (line 2, column 6)";
  same "near miss: the fix, converted, is read" (outcome (set_of "string" "String(3.5)")) "ok";
  same "a boolean in a Set<string> is refused: convert it" (outcome (set_of "string" "true"))
    "kava: type: `true` is boolean, and the Set<string>'s item is string: a Map's key or a Set's item can't be a boolean: convert it: `String(true)` (line 2, column 6)";
  same "a number local in a Set<string> is refused: convert it"
    (outcome "const x: number = 3.5;\nconst s: Set<string> = new Set();\ns.add(x);\nprint_line(`${s.size}`);\n")
    "kava: type: `x` is number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(x)` (line 3, column 7)";
  same "a fraction in a Set<i64> is refused: name the rounding" (outcome (set_of "i64" "3.5"))
    "kava: type: `3.5` is number, and the Set<i64>'s item is i64: a number may hold a fraction or NaN, so name the rounding: `toI64(Math.floor(3.5))` (line 2, column 6)";
  same "near miss: the fix, rounded, is read" (outcome (set_of "i64" "toI64(Math.floor(3.5))")) "ok";
  let set_made source = "const s: Set<string> = new Set([" ^ source ^ "]);\nprint_line(`${s.size}`);\n" in
  same "a number in a Set<string>'s source is refused as the Set's item: convert it" (outcome (set_made "1, 2"))
    "kava: type: `1` is a number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 1, column 7)";
  same "near miss: the source's items converted are read" (outcome (set_made "String(1)")) "ok";
  let map_keyed key = "const m: Map<string, i64> = new Map();\nm.set(" ^ key ^ ", 2);\nprint_line(`${m.has(" ^ key ^ ")}`);\n" in
  same "a number as a Map<string, i64>'s key is refused: convert it" (outcome (map_keyed "1"))
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 2, column 6)";
  same "near miss: the fix, converted, is read" (outcome (map_keyed "String(1)")) "ok";
  same "near miss: an array's item may be retyped as a number"
    (outcome "const xs: string[] = [];\nxs.push(1);\nprint_line(`${xs.length}`);\n")
    "kava: type: `1` is a number, and the string[]'s item is string: type the string[]'s item as `number` (line 2, column 8)"

let () =
  let map_made map pairs = "const m: " ^ map ^ " = new Map([" ^ pairs ^ "]);\nprint_line(`${m.size}`);\n" in
  same "a Map<string, i64> made from its pairs is read" (outcome (map_made "Map<string, i64>" "[\"a\", 1], [\"b\", 2]")) "ok";
  same "a Map<string, i64> made from no pairs is read" (outcome (map_made "Map<string, i64>" "")) "ok";
  same "a number as a Map<string, i64>'s source key is refused: convert it" (outcome (map_made "Map<string, i64>" "[1, 2]"))
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 1, column 7)";
  same "near miss: the source's key converted is read" (outcome (map_made "Map<string, i64>" "[String(1), 2]")) "ok";
  same "a fraction as a Map<i64, string>'s source key is refused: name the rounding" (outcome (map_made "Map<i64, string>" "[1.5, \"a\"]"))
    "kava: type: `1.5` is number, and the Map<i64, string>'s key is i64: a number may hold a fraction or NaN, so name the rounding: `toI64(Math.floor(1.5))` (line 1, column 7)";
  same "near miss: the source's key rounded is read" (outcome (map_made "Map<i64, string>" "[toI64(Math.floor(1.5)), \"a\"]")) "ok";
  same "a string as a Map<string, i64>'s source value is refused: retype the value" (outcome (map_made "Map<string, i64>" "[\"a\", \"b\"]"))
    "kava: type: `\"b\"` is string, and the Map<string, i64>'s value is i64: type the Map<string, i64>'s value as `string` (line 1, column 7)";
  same "near miss: the value retyped is read" (outcome (map_made "Map<string, string>" "[\"a\", \"b\"]")) "ok";
  same "a pair of one item is refused: write `[key, value]`" (outcome (map_made "Map<string, i64>" "[\"a\"]"))
    "kava: type: `[...]` is an item of a Map<string, i64>'s source, and each is a pair written out: write `[key, value]` (line 1, column 7)";
  same "a pair held in a local is refused: write `[key, value]`"
    (outcome "const pair: string[] = [\"a\", \"b\"];\nconst m: Map<string, string> = new Map([pair]);\nprint_line(`${m.size}`);\n")
    "kava: type: `pair` is an item of a Map<string, string>'s source, and each is a pair written out: write `[key, value]` (line 2, column 41)";
  same "a spread of pairs is refused: write the pairs, or add each"
    (outcome "const pairs: string[][] = [];\nconst m: Map<string, string> = new Map([...pairs]);\nprint_line(`${m.size}`);\n")
    "kava: type: `...pairs` is the source of a Map<string, string>, which is made from its pairs written in place: write them, `new Map([[key, value], ...])`, or make it empty, `new Map()`, and add each with `set(key, value)` (line 2, column 44)";
  same "near miss: the pair written out is read" (outcome (map_made "Map<string, string>" "[\"a\", \"b\"]")) "ok";
  let source_refusal text map column =
    "kava: type: `" ^ text ^ "` is the source of a " ^ map ^ ", which is made from its pairs written in place: "
    ^ "write them, `new Map([[key, value], ...])`, or make it empty, `new Map()`, and add each with `set(key, value)` (line 2, column " ^ column ^ ")"
  in
  same "a Map as a typed Map's source is refused: write the pairs, or add each"
    (outcome "const other: Map<string, i64> = new Map();\nconst m: Map<string, i64> = new Map(other);\nprint_line(`${m.size}`);\n")
    (source_refusal "other" "Map<string, i64>" "37");
  same "an array local as a typed Map's source is refused: write the pairs, or add each"
    (outcome "const pairs: string[][] = [[\"a\", \"b\"]];\nconst m: Map<string, string> = new Map(pairs);\nprint_line(`${m.size}`);\n")
    (source_refusal "pairs" "Map<string, string>" "40");
  same "near miss: the Map made empty, each pair added, is read"
    (outcome "const m: Map<string, string> = new Map();\nm.set(\"a\", \"b\");\nprint_line(`${m.size}`);\n") "ok";
  same "a typed parameter's Map source holds its keys too"
    (outcome "function f(m: Map<string, i64>): i64 {\n  return m.size;\n}\nprint_line(`${f(new Map([[1, 2]]))}`);\n")
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 4, column 16)";
  same "near miss: an untyped Map's source is untouched" (outcome "const m = new Map([[1, 2]]);\nprint_line(`${m.size}`);\n") "ok";
  let suggested_declaration refusal =
    let marker = "where it is declared: `" in
    let rec find at =
      if at + String.length marker > String.length refusal then None
      else if String.sub refusal at (String.length marker) = marker then Some (at + String.length marker)
      else find (at + 1)
    in
    Option.bind (find 0) (fun start ->
        let close = String.index_from refusal start '`' in
        let written = String.sub refusal start (close - start) in
        let ellipsis = " = ..." in
        let head = String.length written - String.length ellipsis in
        if head > 0 && String.sub written head (String.length ellipsis) = ellipsis then Some (String.sub written 0 head ^ " = ") else None)
  in
  let fixed_by_its_suggestion ~declared ~rest =
    let refused = outcome (declared ^ rest) in
    match suggested_declaration refused with
    | None -> "no declaration suggested: " ^ refused
    | Some head ->
      let keyword_and_name = String.index_from declared (String.index declared ' ' + 1) ' ' in
      outcome (head ^ String.sub declared (keyword_and_name + 3) (String.length declared - keyword_and_name - 3) ^ rest)
  in
  same "a Map made with no type, passed by its local to a typed parameter: the suggested declaration"
    (outcome "function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconst m = new Map([[1, 2]]);\nprint_line(`${f(m)}`);\n")
    "kava: type: `m` has no known type (`new Map([...])` is an instance, whose types aren't proved yet), and `f`'s parameter `m` is Map<i64, i64>: type `m` where it is declared: `let m: Map<i64, i64> = ...` (line 5, column 17)";
  same "the Map's suggested declaration, written in, compiles"
    (fixed_by_its_suggestion ~declared:"const m = new Map([[1, 2]]);\n" ~rest:"function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nprint_line(`${f(m)}`);\n") "ok";
  same "a Set's, given to a typed local, written in, compiles"
    (fixed_by_its_suggestion ~declared:"const s = new Set([1, 2]);\n" ~rest:"const t: Set<i64> = s;\nprint_line(`${t.size}`);\n") "ok";
  same "near miss: a Map typed where it is declared is read"
    (outcome "function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconst m: Map<i64, i64> = new Map([[1, 2]]);\nprint_line(`${f(m)}`);\n") "ok"

let () =
  let set_from declared source = declared ^ "const s: Set<string> = new Set(" ^ source ^ ");\nprint_line(`${s.size}`);\n" in
  let refusal text column =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items aren't known to be string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column " ^ column ^ ")"
  in
  let named_refusal text column =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items are i64, not string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column " ^ column ^ ")"
  in
  same "a string[] local as a Set<string>'s source is read" (outcome (set_from "const xs: string[] = [\"a\"];\n" "xs")) "ok";
  same "a Set<string> as a Set<string>'s source is read" (outcome (set_from "const t: Set<string> = new Set();\n" "t")) "ok";
  same "a Map's keys() as a Set's source is read" (outcome (set_from "const m: Map<string, i64> = new Map();\n" "m.keys()")) "ok";
  same "a Map's values() as a Set's source is read"
    (outcome "const m: Map<string, i64> = new Map();\nconst s: Set<i64> = new Set(m.values());\nprint_line(`${s.size}`);\n") "ok";
  same "an i64[] local as a Set<string>'s source is refused: write the items, or add each"
    (outcome (set_from "const xs: i64[] = [1];\n" "xs")) (named_refusal "xs" "32");
  same "an untyped array local as a Set<string>'s source is refused: write the items, or add each"
    (outcome (set_from "const xs = [\"a\"];\n" "xs")) (refusal "xs" "32");
  same "a Map's values() of another type as a Set's source is refused: write the items, or add each"
    (outcome (set_from "const m: Map<i64, i64> = new Map();\n" "m.values()")) (named_refusal "m.values()" "32");
  same "near miss: the items written in place are read" (outcome "const s: Set<string> = new Set([\"a\"]);\nprint_line(`${s.size}`);\n") "ok";
  same "near miss: the Set made empty, each item added, is read"
    (outcome "const xs: i64[] = [1];\nconst s: Set<string> = new Set();\nfor (const x of xs) {\n  s.add(String(x));\n}\nprint_line(`${s.size}`);\n") "ok";
  same "near miss: an untyped Set's source is untouched" (outcome "const m = new Map();\nconst s = new Set(m.keys());\nprint_line(`${s.size}`);\n") "ok"

let () =
  let maps = "const m: Map<string, i64> = new Map();\nconst n: Map<i64, i64> = new Map();\nconst c: boolean = true;\n" in
  let set_from lines source = maps ^ lines ^ "const s: Set<string> = new Set(" ^ source ^ ");\nprint_line(`${s.size}`);\n" in
  let refusal text line =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items aren't known to be string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line " ^ line ^ ", column 32)"
  in
  same "an iterator local reassigned is refused" (outcome (set_from "let it = m.keys();\nit = n.values();\n" "it")) (refusal "it" "6");
  same "an iterator local reassigned in a function is refused"
    (outcome (set_from "let it = m.keys();\nfunction g() { it = n.values(); }\ng();\n" "it")) (refusal "it" "7");
  same "an iterator local reassigned in a loop is refused"
    (outcome (set_from "let it = m.keys();\nfor (const x of [1]) { it = n.values(); }\n" "it")) (refusal "it" "6");
  same "an iterator local of two branches is refused" (outcome (set_from "const it = c ? m.keys() : n.values();\n" "it")) (refusal "it" "5");
  same "two iterators at `?:` are refused" (outcome (set_from "" "c ? m.keys() : n.values()")) (refusal "c ? m.keys() : n.values()" "4");
  same "two iterators at `||` are refused" (outcome (set_from "" "m.keys() || n.values()")) (refusal "m.keys() || n.values()" "4");
  same "two iterators at `??` are refused" (outcome (set_from "" "m.keys() ?? n.values()")) (refusal "m.keys() ?? n.values()" "4");
  same "a function's iterator is refused" (outcome (set_from "function f() { return m.keys(); }\n" "f()")) (refusal "f()" "5");
  same "near miss: the iterator written in place is read" (outcome (set_from "" "m.keys()")) "ok";
  same "a Set of a Set<i64> as a Set<i64>'s source is read"
    (outcome "const t: Set<i64> = new Set();\nconst s: Set<i64> = new Set(new Set(t));\nprint_line(`${s.size}`);\n") "ok";
  same "an i32[] as a Set<i64>'s source is refused, its items named"
    (outcome "const xs: i32[] = [1];\nconst s: Set<i64> = new Set(xs);\nprint_line(`${s.size}`);\n")
    "kava: type: `xs` is the source of a Set<i64>, and its items are i32, not i64: write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column 29)";
  same "near miss: the Set made empty, each item converted and added, is read"
    (outcome "const xs: i32[] = [1];\nconst s: Set<i64> = new Set();\nfor (const x of xs) {\n  s.add(toI64(x));\n}\nprint_line(`${s.size}`);\n") "ok"

let () =
  same "the parser's refusal names JavaScript's reading" (Shared_refusal.refusal_text New_type_arguments)
    "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`";
  same "a Map made with its type, held by an untyped local, is read"
    (outcome "const m = new Map<string, i64>();\nm.set(\"a\", 1);\nprint_line(`${m.size}`);\n") "ok";
  same "a Set made with its type from items in place is read" (outcome "const s = new Set<i64>([1, 2]);\nprint_line(`${s.has(1)}`);\n") "ok";
  same "the same type at a typed place is read" (outcome "const s: Set<i64> = new Set<i64>([1]);\nprint_line(`${s.size}`);\n") "ok";
  same "a typed make passed to a typed parameter is read"
    (outcome "function count(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nprint_line(`${count(new Map<i64, i64>())}`);\n") "ok";
  same "another type at a typed place is refused, naming the type written"
    (outcome "const m: Map<i64, i64> = new Map<string, i64>();\nprint_line(`${m.size}`);\n")
    "kava: type: `new Map()` is Map<string, i64>, and `m` is Map<i64, i64>: type `m` as `Map<string, i64>` (line 1, column 26)";
  same "a typed make's items are held to its type"
    (outcome "const s = new Set<i64>([\"a\"]);\nprint_line(`${s.size}`);\n")
    "kava: type: `\"a\"` is string, and the Set<i64>'s item is i64: type the Set<i64>'s item as `string` (line 1, column 7)";
  same "a typed make's methods are held to its type"
    (outcome "const m = new Map<string, i64>();\nm.set(\"a\", \"b\");\nprint_line(`${m.size}`);\n")
    "kava: type: `\"b\"` is string, and the Map<string, i64>'s value is i64: type the Map<string, i64>'s value as `string` (line 2, column 6)";
  same "a class's type argument on `new` is refused at its `<`"
    (outcome "class C {\n  n: i64 = 0;\n}\nconst c = new C<i64>();\nprint_line(`${c.n}`);\n")
    "kava: a type argument on `new` is read for `Map`, `Set` and `Array`; an instance of `C` has its class's type, so write `new C(...)` (line 4, column 16)";
  same "near miss: the class's `new` with none is read" (outcome "class C {\n  n: i64 = 0;\n}\nconst c = new C();\nprint_line(`${c.n}`);\n") "ok";
  same "near miss: the comparison in parentheses is read as JavaScript reads it" (outcome "const b = (new Set()) < 3;\nprint_line(`${b}`);\n") "ok";
  same "near miss: in typed code, the comparison is typing's to refuse" (outcome "function f(): boolean {\n  return (new Set()) < 3;\n}\nprint_line(`${f()}`);\n")
    "kava: type: `new Set()` and `3` are compared, but `new Set()` has no proved type: annotate where it comes from with its type (line 2, column 22)"

let () =
  let program q_type q_value = "const p: { x: i64, y: i64 } = { x: 1, y: 2 };\nconst q: " ^ q_type ^ " = " ^ q_value ^ ";\nprint_line(`${p === q}`);\n" in
  same "a record compared with its fields in another order is one type" (outcome (program "{ y: i64, x: i64 }" "{ y: 2, x: 1 }")) "ok";
  same "near miss: in the same order, read" (outcome (program "{ x: i64, y: i64 }" "{ x: 1, y: 2 }")) "ok";
  same "near miss: another record is refused, naming no conversion" (outcome (program "{ x: i64 }" "{ x: 1 }"))
    "kava: type: `p === q` compares { x: i64, y: i64 } and { x: i64 }, two types, and an operator takes two values of one type: give both values one type (line 3, column 15)";
  same "near miss: two numbers are still told their conversion"
    (outcome "const a: i64 = 1;\nconst b: number = 2;\nprint_line(`${a < b}`);\n")
    "kava: type: `a < b` compares i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(a)`) (line 3, column 15)";
  let coerced value = "function f(b: boolean): i64 {\n  const z = " ^ value ^ ";\n  return 1;\n}\nprint_line(`${f(true)}`);\n" in
  same "a boolean times a number is told the choice that makes it one" (outcome (coerced "b * 2"))
    "kava: type: `b * 2` multiplies boolean and number, and a boolean is no number: write `(b ? 1 : 0)` (line 2, column 13)";
  same "near miss: the boolean on the right is the one named" (outcome (coerced "2 * b"))
    "kava: type: `2 * b` multiplies number and boolean, and a boolean is no number: write `(b ? 1 : 0)` (line 2, column 15)";
  same "near miss: the suggested fix compiles" (outcome (coerced "(b ? 1 : 0) * 2")) "ok"

let () =
  let typed body = "function f(n: i64): i64 {\n" ^ body ^ "  return n;\n}\nprint_line(`${f(1)}`);\n" in
  same "a local a string literal starts infers string" (outcome (typed "  let t = \"\";\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same "near miss: a string written to it is read" (outcome (typed "  let t = \"\";\n  t = \"a\";\n")) "ok";
  same "a local a template literal starts infers string" (outcome (typed "  let t = `a${n}`;\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same "a string literal compared with a number is refused" (outcome (typed "  print_line(`${\"1\" === 1}`);\n"))
    "kava: type: `\"1\" === 1` compares string and number: convert one (`String(1)`) (line 2, column 21)";
  same "near miss: the fix, one side converted, compiles" (outcome (typed "  print_line(`${\"1\" === String(1)}`);\n")) "ok";
  same "near miss: the number on the left is the one converted" (outcome (typed "  print_line(`${n !== \"1\"}`);\n"))
    "kava: type: `n !== \"1\"` compares i64 and string: convert one (`String(n)`) (line 2, column 17)";
  same "near miss: that fix compiles" (outcome (typed "  print_line(`${String(n) !== \"1\"}`);\n")) "ok";
  same "near miss: in arithmetic a string and a number name no conversion" (outcome (typed "  print_line(`${\"1\" * n}`);\n"))
    "kava: type: `\"1\" * n` multiplies string and i64, two types, and an operator takes two values of one type: give both values one type (line 2, column 21)";
  same "a template literal compared with a number is refused" (outcome (typed "  print_line(`${`${n}` !== 1}`);\n"))
    "kava: type: `a template !== 1` compares string and number: convert one (`String(1)`) (line 2, column 24)";
  same "near miss: in untyped code, the comparison is JavaScript's" (outcome "print_line(`${\"1\" === 1}`);\n") "ok";
  same "a literal local written only by bitwise answers is an i32" (outcome "let flags = 0;\nflags |= 4;\nflags &= ~1;\nprint_line(`${flags}`);\n") "ok";
  same "near miss: a bitwise read alone gives no i32" (outcome "let y = 1;\ny = y * 2;\nprint_line(`${y | 0}`);\n")
    "kava: type: `y | 0` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 3, column 15)";
  same "a string literal's length is a typed i64" (outcome (typed "  print_line(`${\"abc\".length + 0.5}`);\n"))
    "kava: type: `\"abc\".length + 0.5` adds i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(\"abc\".length)`) (line 2, column 22)";
  same "a conditional's i32 and i64 arms meet at i64 (LANGUAGE.md 2.2: an i32 widens exactly)" (outcome "function f(a: i32, b: i64): i64 {\n  return a < 0 ? a : b;\n}\nprint_line(`${f(1, 2)}`);\n") "ok";
  same "a conditional's i32 and number arms meet at number" (outcome "function f(a: i32, b: number): number {\n  return a < 0 ? a : b;\n}\nprint_line(`${f(1, 2.5)}`);\n") "ok";
  same "near miss: an i64 arm and a number arm don't meet" (outcome "function f(a: i64, b: number): number {\n  return a < 0 ? a : b;\n}\nprint_line(`${f(1, 2.5)}`);\n")
    "kava: type: `(a < 0) ? a : b` has no known type (it is one of two values that differ), and `f`'s result is number: convert it to its type where it comes from: `toNumber(...)` of a number, or annotate its source as `number` (line 2, column 10)";
  same "an assignment inside an expression is refused (Steve 12-20: one effect per statement)" (outcome "let s = \"a\";\nlet t = \"b\";\nt = (s += \"x\");\nprint_line(`${t}`);\n")
    "kava: `s += \"x\"` is an assignment inside an expression: write it as a statement of its own, then use what it sets (line 3, column 6)";
  same "near miss: the same as two statements" (outcome "let s = \"a\";\nlet t = \"b\";\ns += \"x\";\nt = s;\nprint_line(`${t}`);\n") "ok";
  same "of two nested writes, the first in the source is named"
    (outcome "let a = 0;\nlet b = 0;\nlet c = 0;\nif ((a = 1) === 1) { b = (c = 2); }\nprint_line(`${a}`);\n")
    "kava: `a = 1` is an assignment inside an expression: write it as a statement of its own, then use what it sets (line 4, column 6)";
  same "of a store's two nested writes, the key's is named first"
    (outcome "const o = [0, 0];\nlet i = 0;\nlet j = 0;\no[++i] = (j = 1);\nprint_line(`${j}`);\n")
    "kava: `++i` is a step inside an expression: write it as a statement of its own, then use what it sets (line 4, column 3)";
  same "a write in a parameter's default is refused"
    (outcome "let x = 0;\nfunction f(p = (x = 1)) {\n  return p;\n}\nprint_line(`${f()}`);\n")
    "kava: `x = 1` is an assignment inside an expression: write it as a statement of its own, then use what it sets (line 2, column 17)";
  same "near miss: converted, loose code adds it" (outcome "print_line(`${toNumber(\"abc\".length) + 0.5}`);\n") "ok";
  same "a string literal ordered against a number is refused" (outcome (typed "  print_line(`${\"a\" < n}`);\n"))
    "kava: type: `\"a\" < n` compares string and i64: convert one (`String(n)`) (line 2, column 21)";
  same "near miss: the fix, the number converted, compiles" (outcome (typed "  print_line(`${\"a\" < String(n)}`);\n")) "ok";
  same "a string literal subtracted is refused, naming no conversion" (outcome (typed "  print_line(`${\"a\" - 1}`);\n"))
    "kava: type: `\"a\" - 1` subtracts string and number, two types, and an operator takes two values of one type: give both values one type (line 2, column 21)";
  same "near miss: a string literal plus a number concatenates" (outcome (typed "  print_line(`${\"a\" + n}`);\n")) "ok";
  same "String(n) compared with a number is refused" (outcome (typed "  print_line(`${String(n) === 1}`);\n"))
    "kava: type: `String(n) === 1` compares string and number: convert one (`String(1)`) (line 2, column 17)";
  same "near miss: String(n) compared with a string compiles" (outcome (typed "  print_line(`${String(n) === \"1\"}`);\n")) "ok";
  same "a local String(n) starts infers string" (outcome (typed "  let t = String(n);\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same "typeof's answer compared with a number is refused" (outcome (typed "  print_line(`${typeof n === 1}`);\n"))
    "kava: type: `typeof n === 1` compares string and number: convert one (`String(1)`) (line 2, column 17)";
  same "near miss: typeof's answer compared with a string compiles" (outcome (typed "  print_line(`${typeof n === \"number\"}`);\n")) "ok";
  same "typeof's answer compared with a string it never answers is refused" (outcome (typed "  print_line(`${typeof n === \"numbr\"}`);\n"))
    "kava: type: `typeof n === \"numbr\"` is always false: `typeof` never answers \"numbr\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 17)";
  same "the string first, and with !==, is refused too" (outcome (typed "  print_line(`${\"numbr\" !== typeof n}`);\n"))
    "kava: type: `\"numbr\" !== typeof n` is always true: `typeof` never answers \"numbr\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 25)";
  same "near miss: an answer, the string first, with !==, compiles" (outcome (typed "  print_line(`${\"bigint\" !== typeof n}`);\n")) "ok";
  same "a template with no substitution is a written string too" (outcome (typed "  print_line(`${typeof n === `symbol`}`);\n"))
    "kava: type: `typeof n === a template` is always false: `typeof` never answers \"symbol\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 17)";
  same "near miss: a string held in a local is not read" (outcome (typed "  const s = \"numbr\";\n  print_line(`${typeof n === s}`);\n")) "ok";
  same "near miss: in untyped code, typeof compares with any string as JavaScript's" (outcome "let n = 1;\nprint_line(`${typeof n === \"numbr\"} ${\"numbr\" !== typeof n}`);\n") "ok";
  same "near miss: in untyped code, String(n) and typeof compare as JavaScript's" (outcome "let n = 1;\nprint_line(`${String(n) === 1} ${typeof n === 1}`);\n") "ok";
  same "a string literal passed to an i64 parameter is refused"
    (outcome "function h(a: i64): i64 {\n  return a;\n}\nprint_line(`${h(\"a\")}`);\n")
    "kava: type: `\"a\"` is string, and `h`'s parameter `a` is i64: type `h`'s parameter `a` as `string` (line 4, column 16)";
  same "a string literal's length divided is refused, as a typed string's is" (outcome (typed "  print_line(`${\"ab\".length / 2}`);\n"))
    "kava: type: `\"ab\".length / 2` divides i64s, and its answer is a fraction: write `divTrunc(\"ab\".length, 2)`, or convert both (`toNumber`) (line 2, column 21)";
  check "a string literal's length times a big literal is read, and its overflow trap is recorded"
    (outcome (typed "  print_line(`${\"ab\".length * 3000000000}`);\n") = "ok"
     && List.exists (fun (trap : Trap.t) -> match trap.operation with Integer_trap (Overflow, I64) -> trap.position.line = 2 | _ -> false)
          (traps (typed "  print_line(`${\"ab\".length * 3000000000}`);\n")))

let () =
  finish "TYPING WALK"
