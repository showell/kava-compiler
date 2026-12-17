(* The typing walk's plants (the U4/U5 design's section 7, U5-2): each
   case beside its near miss, run through the hand middle's steps up to
   and including typing (Kava_program.typed). A refusal's expected text is
   the Roc's, byte for byte, as roc-js-interpreter's `kava strip` printed it
   for the same program, or, for a rule kava made its own, kava's own text.
   The growth cases hold the walk's allocation at
   500 and 2000 terms, linear 4, quadratic 16, failing past 8. It prints
   `TYPING WALK: N of N cases`. *)

open Middle

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let same_text name actual expected =
  incr checks;
  if actual <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got:      %S\n  expected: %S\n" name actual expected
  end

let typed text = Kava_program.typed ~file:"plant.kava" text

(* A program's outcome as `kava strip` prints a refusal, or `ok`. *)
let outcome text =
  match typed text with
  | Error (refusal : Refusal.t) -> Printf.sprintf "kava: %s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column
  | Ok _ -> "ok"

let traps text = match typed text with Ok typed -> typed.proved.traps | Error refusal -> failwith ("a plant refused: " ^ refusal.why)

let trap_at line column (operation : Trap.operation) (trap : Trap.t) = trap.position.line = line && trap.position.column = column && trap.operation = operation

let i32_past = "`3000000000` is out of i32's range, from -2147483648 to 2147483647: type it `i64`"

let functions names = String.concat "" (List.map (fun name -> Printf.sprintf "function %s(n: i32): i32 {\n  return n;\n}\n" name) names)

(* ---- Refusal order under C7: an object's fields in written order. ---- *)
let () =
  let program fields = functions [ "g" ] ^ "const p: { x: i32 } = { " ^ fields ^ " };\nconsole.log(p.x);\n" in
  same_text "a field the record lacks refuses before a later field's argument" (outcome (program "y: 1, x: g(\"s\")"))
    "kava: type: this object has a field `y`, which `{ x: i32 }` lacks: drop it, or add it to the type (line 4, column 7)";
  same_text "near miss: with no `y`, the argument refuses"
    (outcome (program "x: g(\"s\")"))
    "kava: type: `\"s\"` is string, and `g`'s parameter `n` is i32: type `g`'s parameter `n` as `string` (line 4, column 29)"

(* ---- `here`: a literal refused inside a call names the call's `(`. ---- *)
let () =
  let program literal = functions [ "g" ] ^ "const x: i32 = g(" ^ literal ^ ");\nconsole.log(x);\n" in
  same_text "a literal in a call in a declarator is refused at the call" (outcome (program "3000000000")) ("kava: type: " ^ i32_past ^ " (line 4, column 17)");
  same_text "near miss: in range, read" (outcome (program "2000000000")) "ok";
  same_text "near miss: the literal out of the call is refused at its declarator"
    (outcome (functions [ "g" ] ^ "const x: i32 = 3000000000;\nconsole.log(g(x));\n")) ("kava: type: " ^ i32_past ^ " (line 4, column 7)")

(* ---- settle's `here`: a literal settled after its sibling's walk. ---- *)
let () =
  let left literal = functions [ "f"; "g" ] ^ "const n: i32 = 1;\nconst x: i32 = " ^ literal ^ " + f(g(n));\nconsole.log(x);\n" in
  same_text "a left literal is refused where the right operand's last call left `here`" (outcome (left "3000000000")) ("kava: type: " ^ i32_past ^ " (line 8, column 32)");
  same_text "near miss: in range, read" (outcome (left "2000000000")) "ok";
  same_text "near miss: a sibling with no call leaves `here` at the operator"
    (outcome (functions [ "f"; "g" ] ^ "const n: i32 = 1;\nconst x: i32 = 3000000000 + n;\nconsole.log(x);\n")) ("kava: type: " ^ i32_past ^ " (line 8, column 27)");
  let right literal = functions [ "h" ] ^ "const n: i32 = 1;\nconst y: i32 = h(n + " ^ literal ^ ");\nconsole.log(y);\n" in
  same_text "a right literal inside a call is refused at its operator" (outcome (right "3000000000")) ("kava: type: " ^ i32_past ^ " (line 5, column 20)");
  same_text "near miss: in range, read" (outcome (right "2000000000")) "ok";
  same_text "near miss: the literal out of the call, settled after it, is refused at the call's `(`"
    (outcome (functions [ "h" ] ^ "const n: i32 = 1;\nconst y: i32 = h(n) + 3000000000;\nconsole.log(y);\n")) ("kava: type: " ^ i32_past ^ " (line 5, column 17)")

(* ---- settle's `here` in a ternary: its test's walk replayed, or none. ---- *)
let () =
  let program sum = functions [ "f" ] ^ "const n: i32 = 1;\nconst c: boolean = true;\nconst x: i32 = " ^ sum ^ ";\nconsole.log(x);\n" in
  same_text "a ternary whose test moves nothing: its literal is refused where its other arm's walk left `here`"
    (outcome (program "f(n) + (c ? 3000000000 : -1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 41)");
  same_text "near miss: an arm that moves nothing leaves `here` at the left operand's call"
    (outcome (program "f(n) + (c ? 3000000000 : 1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 17)");
  same_text "near miss: a test that moves `here` is replayed: the literal is refused at its `>`"
    (outcome (program "f(n) + (n > 0 ? 3000000000 : -1)")) ("kava: type: " ^ i32_past ^ " (line 6, column 26)")

(* ---- An instance's member: placed where its receiver's walk left `here`. ---- *)
let () =
  let program tail = "class C {\n  v: i32 = 0;\n}\nfunction mk(n: i32): C {\n  return new C();\n}\nconst a: C = new C();\n" ^ tail in
  let missing text column = Printf.sprintf "kava: type: `%s`: class `C` has no method `nosuch`: declare it among its members (line 8, column %d)" text column in
  same_text "a method of a placeless receiver is refused where the receiver's call left `here`"
    (outcome (program "console.log((true ? a : mk(1)).nosuch());\n")) (missing "(true ? a : mk(1)).nosuch()" 27);
  same_text "near miss: a receiver that moves nothing leaves `here` at the call"
    (outcome (program "console.log((true ? a : a).nosuch());\n")) (missing "(true ? a : a).nosuch()" 34);
  let keys text column = Printf.sprintf "kava: type: `%s`: class `C` has no method `keys`: declare it among its members (line 8, column %d)" text column in
  same_text "a loop's `keys()` of a placeless receiver: the same place"
    (outcome (program "for (const x of (true ? a : mk(1)).keys()) {\n  console.log(x);\n}\n")) (keys "(true ? a : mk(1)).keys()" 31);
  same_text "near miss: its receiver moving nothing, at the call"
    (outcome (program "for (const x of (true ? a : a).keys()) {\n  console.log(x);\n}\n")) (keys "(true ? a : a).keys()" 36);
  same_text "a field read of a placeless receiver: the same place"
    (outcome (program "console.log((true ? a : mk(1)).w);\n"))
    "kava: type: `(true ? a : mk(1)).w`: class `C` declares no field `w`: declare it among `C`'s members: `w: <its type> = <a literal>;` (line 8, column 27)"

(* ---- member_written: a plain `=` keeps its object's walk. ---- *)
let () =
  let program write = "const rs: { f: i32 }[] = [{ f: 1 }];\nlet i: i32 = 3;\n" ^ write ^ ";\nconsole.log(rs.length);\n" in
  check "`rs[i].f = 2` keeps its item read's trap" (List.exists (trap_at 3 3 (Item_trap Indexed)) (traps (program "rs[i].f = 2")));
  let combined = traps (program "rs[i].f += 2") in
  check "near miss: `rs[i].f += 2` keeps it once, and its compound trap"
    (List.length (List.filter (trap_at 3 3 (Item_trap Indexed)) combined) = 1 && List.exists (trap_at 3 1 (Integer_trap (Compound Add_assign, I32))) combined);
  let object_program declaration =
    "function at(xs: { x: i32 }[], i: i32): { x: i32 } {\n  return xs[i];\n}\nconst pair: { x: i32 }[] = [{ x: 1 }];\n" ^ declaration
    ^ "\nat(pair, s).x = 9;\nconsole.log(pair.length);\n"
  in
  same_text "a refusal inside the written object is kept" (outcome (object_program "const s: string = \"a\";"))
    "kava: type: `s` is string, and `at`'s parameter `i` is i32: type `at`'s parameter `i` as `string` (line 6, column 10)";
  same_text "near miss: an i32 index, read" (outcome (object_program "const s: i32 = 0;")) "ok"

(* ---- settle: a trap inside a literal sum is met once. ---- *)
let () =
  let program sum = "function f(i: i32): i32 {\n  return " ^ sum ^ ";\n}\nconsole.log(f(3));\n" in
  let met = traps (program "1 + (i % 2 === 0 ? 1 : 0)") in
  check "a remainder in a ternary's test beside a literal traps once" (List.length (List.filter (trap_at 2 17 (Integer_trap (Remainder, I32))) met) = 1);
  check "near miss: the sum's own overflow trap is there too" (List.exists (fun (trap : Trap.t) -> trap.operation = Integer_trap (Overflow, I32)) met)

(* ---- Growth: the walk's words at 500 and 2000 terms. ---- *)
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
  let sum count = "const x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "1")) ^ ";\nconsole.log(x);\n" in
  linear "settle: a sum of integer literals" sum;
  let ternaries count = "const c: boolean = true;\nconst x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "(c ? 1 : 2)")) ^ ";\nconsole.log(x);\n" in
  linear "settle's table: a sum of literal ternaries" ternaries;
  let near count = "const x: i32 = " ^ String.concat " + " (List.init count (fun _ -> "1")) ^ ";\n" in
  check "near miss: a sum's words grow with its terms" (words (near 2000) > words (near 500))

(* ---- Growth: typing's own words on a wide record. ---- *)
(* A record of n fields, written out once as a literal and passed n times:
   typing spelled the record at each field of the literal and at each
   argument held to it (Kava_types.equal), n^2 words. Typing's words
   alone, at n and 4n, the steps before it run outside the count. *)
let typing_words text =
  let ok = function Ok v -> v | Error (refusal : Refusal.t) -> failwith ("a growth program refused: " ^ refusal.why) in
  let ruled = ok (Kava_program.ruled ~file:"plant.kava" text) in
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
    Printf.sprintf "type R = { %s };\nfunction h(r: R): i64 { return r.f0.length; }\n%sconst o: R = { %s };\nlet u: i64 = 0;\n%sconsole.log(u);\n" fields callers values calls
  in
  let ratio = typing_words (wide 400) /. typing_words (wide 100) in
  Printf.printf "a wide record: typing's words at 400 fields / at 100: %.2f\n" ratio;
  check (Printf.sprintf "a wide record is typed in linear words (at 400 fields / at 100: %.2f; linear 4, quadratic 16, bound 8)" ratio) (ratio < 8.0)

(* ---- Growth in time alone: the steps taken to find places. ---- *)
let place_steps text =
  let before = Typing_walk.place_steps_taken () in
  (match typed text with Ok _ -> () | Error refusal -> failwith ("a growth program refused: " ^ refusal.why));
  Typing_walk.place_steps_taken () - before

let () =
  let joined count =
    (* `s` and `b` untyped, so each `||` joins two plain booleans and holds
       both sides (Typing_locals.joined_kept), whose place is the side's,
       the whole chain below on the left. *)
    "const k: i32 = 1;\nconst s = \"a\";\nconst b = " ^ String.concat " || " (List.init count (fun _ -> "s.length < 2")) ^ ";\nconsole.log(b, k);\n"
  in
  let small = place_steps (joined 500) and large = place_steps (joined 2000) in
  Printf.printf "an `||` chain: place steps at 2000 terms / at 500: %d / %d\n" large small;
  check "an `||` chain finds no place per level (place steps at 2000 terms at most 8 times those at 500)" (large <= 8 * max 1 small);
  (* Near miss: each argument held to a parameter finds its own place, a
     step or two each, so the count grows with the program, linearly. *)
  let held count = "function f(n: i32): i32 {\n  return n;\n}\nconst n: i32 = 1;\nconsole.log(" ^ String.concat ", " (List.init count (fun _ -> "f(n)")) ^ ");\n" in
  let small = place_steps (held 500) and large = place_steps (held 2000) in
  check (Printf.sprintf "near miss: arguments held find their places, linearly (%d at 500, %d at 2000)" small large) (small > 0 && large > small && large <= 8 * small)

(* ---- `Math.imul`: two i32s, an i32, its literals settled to i32. ---- *)
let () =
  let program declared call = declared ^ "const p: i32 = " ^ call ^ ";\nconsole.log(p);\n" in
  let i32s = "const a: i32 = 65536;\nconst b: i32 = 32768;\n" in
  same_text "two i32s give an i32" (outcome (program i32s "Math.imul(a, b)")) "ok";
  same_text "integer literals settle to i32" (outcome (program i32s "Math.imul(a, -3)")) "ok";
  (* A refusal in the call is placed at its `(`, as any call's argument is. *)
  same_text "a literal past i32's range is refused" (outcome (program i32s "Math.imul(a, 3000000000)")) ("kava: type: " ^ i32_past ^ " (line 3, column 25)");
  same_text "near miss: a number argument converted"
    (outcome (program (i32s ^ "const x: number = 2;\n") "Math.imul(toI32(x), b)")) "ok";
  same_text "a number argument is refused, naming toI32"
    (outcome (program (i32s ^ "const x: number = 2;\n") "Math.imul(x, b)"))
    "kava: type: `Math.imul(x, b)` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 4, column 25)";
  same_text "near miss: an i64 argument converted"
    (outcome (program (i32s ^ "const n: i64 = 5;\n") "Math.imul(toI32(n), b)")) "ok";
  same_text "an i64 argument is refused, naming toI32"
    (outcome (program (i32s ^ "const n: i64 = 5;\n") "Math.imul(n, b)"))
    "kava: type: `Math.imul(n, b)` takes i32s, and its operands are i64: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 4, column 25)";
  same_text "one argument is refused" (outcome (program i32s "Math.imul(a)"))
    "kava: arity: `Math.imul` takes exactly 2 arguments, and is given 1: pass exactly those (line 3, column 25)";
  same_text "near miss: untyped, Math.imul stays JavaScript's" (outcome "const x = 2.5;\nconsole.log(Math.imul(x, 3));\n") "ok"

(* ---- Read before its declaration, inside a function's body: the body's
   straight line, a block of it included (Typing_reads.name_read). ---- *)
let () =
  let body first second = "function f(): i32 {\n  " ^ first ^ "\n  " ^ second ^ "\n  return a;\n}\nconsole.log(f());\n" in
  same_text "a body's read of a const declared below it is refused"
    (outcome (body "const a: i32 = b + 1;" "const b: i32 = 2;"))
    "kava: type: `b` is declared at line 3; JavaScript throws if it's read before then: move the declaration up (line 2, column 18)";
  same_text "near miss: declared above the read" (outcome (body "const b: i32 = 2;" "const a: i32 = b + 1;")) "ok";
  same_text "a read in a block of the body, before the body's declaration, is refused"
    (outcome "function f(): i32 {\n  if (true) {\n    const a: i32 = b + 1;\n    return a;\n  }\n  const b: i32 = 2;\n  return b;\n}\nconsole.log(f());\n")
    "kava: type: `b` is declared at line 6; JavaScript throws if it's read before then: move the declaration up (line 3, column 20)";
  same_text "near miss: a body may read a top-level const declared below the function"
    (outcome "function f(): i32 {\n  return b + 1;\n}\nconst b: i32 = 2;\nconsole.log(f());\n") "ok"

(* ---- `>>>`: on an i32 it gives an i64; on a number or an i64 it is
   refused as the other bitwise operators are, naming toI32. ---- *)
let () =
  same_text "`>>>` of a number is refused, naming toI32" (outcome "const a: number = 1.5;\nconsole.log(a >>> 0);\n")
    "kava: type: `a >>> 0` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 2, column 13)";
  same_text "near miss: the number converted" (outcome "const a: number = 1.5;\nconsole.log(toI32(a) >>> 0);\n") "ok";
  same_text "`>>>` of an i64 is refused, naming toI32" (outcome "const n: i64 = 5;\nconsole.log(n >>> 0);\n")
    "kava: type: `n >>> 0` takes i32s, and its operands are i64: JavaScript would cut their bits to 32: convert them, `toI32(...)` (line 2, column 13)";
  same_text "`>>>` of an i32 gives an i64" (outcome "const a: i32 = 3;\nconst u: i64 = a >>> 0;\nconsole.log(u);\n") "ok";
  same_text "near miss: so it fits no i32 place"
    (outcome "const a: i32 = 3;\nconst u: i32 = a >>> 0;\nconsole.log(u);\n")
    "kava: type: `a >>> 0` is i64, and `u` is i32: an i64 may be past an i32's range: write `toI32(a >>> 0)`, which traps when it is (line 2, column 16)";
  same_text "near miss: untyped, `>>>` stays JavaScript's" (outcome "const a = 1.5;\nconsole.log(a >>> 0);\n") "ok"

(* ---- A class's declared field typed with an alias: the reader resolves
   it (Type_aliases.resolved), so the field is exactly the alias's type. ---- *)
let () =
  let program tail = "type Count = i32;\nclass C {\n  n: Count = 0;\n}\nconst c: C = new C();\n" ^ tail in
  same_text "an aliased field is written and read as its type" (outcome (program "c.n = 5;\nconst k: i32 = c.n;\nconsole.log(k);\n")) "ok";
  same_text "a write of another type to an aliased field is refused, naming the alias's type"
    (outcome (program "c.n = \"s\";\nconsole.log(c.n);\n"))
    "kava: type: `\"s\"` is string, and `c.n` is i32: type `c.n` as `string` (line 6, column 1)";
  same_text "a read of an aliased field into another type is refused"
    (outcome (program "const s: string = c.n;\nconsole.log(s);\n"))
    "kava: type: `c.n` is i32, and `s` is string: type `s` as `i32` (line 6, column 19)";
  same_text "an aliased field's value of another type is refused, naming the alias's type"
    (outcome "type Count = i32;\nclass C {\n  n: Count = \"s\";\n}\nconst c: C = new C();\nconsole.log(c.n);\n")
    "kava: type: `C`'s field `n` is given `\"s\"`, and a declared field's value is a literal of its type: write `n: i32 = <a literal>;` and set `this.n = \"s\"` in the constructor (line 3, column 3)"

(* ---- A Map's key or a Set's item named by an alias: Type_syntax refuses
   the name as it reads the type, before the aliases resolve, and says to
   write the key type out. ---- *)
let () =
  let program key = "type Name = string;\nconst s: Set<" ^ key ^ "> = new Set();\ns.add(\"a\");\nconsole.log(s.has(\"a\"));\n" in
  same_text "an alias as a Set's item is refused: write the key type out" (outcome (program "Name"))
    "kava: a Map's key or a Set's item is `string`, `i32` or `i64` written out, not a name (`Name`), even one that aliases a string: write the type itself, or key an object by a string or an integer id (line 2, column 14)";
  same_text "near miss: the key type written out is read" (outcome (program "string")) "ok"

(* ---- A number at a Map's key or a Set's item: the fix converts the value,
   since the key's type can't become a number; each fix is the near miss. ---- *)
let () =
  let set_of item added = "const s: Set<" ^ item ^ "> = new Set();\ns.add(" ^ added ^ ");\nconsole.log(s.has(" ^ added ^ "));\n" in
  same_text "a number literal in a Set<string> is refused: convert it" (outcome (set_of "string" "3.5"))
    "kava: type: `3.5` is number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(3.5)` (line 2, column 6)";
  same_text "near miss: the fix, converted, is read" (outcome (set_of "string" "String(3.5)")) "ok";
  same_text "a boolean in a Set<string> is refused: convert it" (outcome (set_of "string" "true"))
    "kava: type: `true` is boolean, and the Set<string>'s item is string: a Map's key or a Set's item can't be a boolean: convert it: `String(true)` (line 2, column 6)";
  same_text "a number local in a Set<string> is refused: convert it"
    (outcome "const x: number = 3.5;\nconst s: Set<string> = new Set();\ns.add(x);\nconsole.log(s.size);\n")
    "kava: type: `x` is number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(x)` (line 3, column 7)";
  same_text "a fraction in a Set<i64> is refused: name the rounding" (outcome (set_of "i64" "3.5"))
    "kava: type: `3.5` is number, and the Set<i64>'s item is i64: a number may hold a fraction or NaN, so name the rounding: `toI64(Math.floor(3.5))` (line 2, column 6)";
  same_text "near miss: the fix, rounded, is read" (outcome (set_of "i64" "toI64(Math.floor(3.5))")) "ok";
  let set_made source = "const s: Set<string> = new Set([" ^ source ^ "]);\nconsole.log(s.size);\n" in
  same_text "a number in a Set<string>'s source is refused as the Set's item: convert it" (outcome (set_made "1, 2"))
    "kava: type: `1` is a number, and the Set<string>'s item is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 1, column 7)";
  same_text "near miss: the source's items converted are read" (outcome (set_made "String(1)")) "ok";
  let map_keyed key = "const m: Map<string, i64> = new Map();\nm.set(" ^ key ^ ", 2);\nconsole.log(m.has(" ^ key ^ "));\n" in
  same_text "a number as a Map<string, i64>'s key is refused: convert it" (outcome (map_keyed "1"))
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 2, column 6)";
  same_text "near miss: the fix, converted, is read" (outcome (map_keyed "String(1)")) "ok";
  same_text "near miss: an array's item may be retyped as a number"
    (outcome "const xs: string[] = [];\nxs.push(1);\nconsole.log(xs.length);\n")
    "kava: type: `1` is a number, and the string[]'s item is string: type the string[]'s item as `number` (line 2, column 8)"

(* ---- A typed Map's source: its pairs written in place, each key held as
   the Map's key (a key place), each value as its value; any other source
   or pair is refused, beside the near miss its fix writes. ---- *)
let () =
  let map_made map pairs = "const m: " ^ map ^ " = new Map([" ^ pairs ^ "]);\nconsole.log(m.size);\n" in
  same_text "a Map<string, i64> made from its pairs is read" (outcome (map_made "Map<string, i64>" "[\"a\", 1], [\"b\", 2]")) "ok";
  same_text "a Map<string, i64> made from no pairs is read" (outcome (map_made "Map<string, i64>" "")) "ok";
  same_text "a number as a Map<string, i64>'s source key is refused: convert it" (outcome (map_made "Map<string, i64>" "[1, 2]"))
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 1, column 7)";
  same_text "near miss: the source's key converted is read" (outcome (map_made "Map<string, i64>" "[String(1), 2]")) "ok";
  same_text "a fraction as a Map<i64, string>'s source key is refused: name the rounding" (outcome (map_made "Map<i64, string>" "[1.5, \"a\"]"))
    "kava: type: `1.5` is number, and the Map<i64, string>'s key is i64: a number may hold a fraction or NaN, so name the rounding: `toI64(Math.floor(1.5))` (line 1, column 7)";
  same_text "near miss: the source's key rounded is read" (outcome (map_made "Map<i64, string>" "[toI64(Math.floor(1.5)), \"a\"]")) "ok";
  same_text "a string as a Map<string, i64>'s source value is refused: retype the value" (outcome (map_made "Map<string, i64>" "[\"a\", \"b\"]"))
    "kava: type: `\"b\"` is string, and the Map<string, i64>'s value is i64: type the Map<string, i64>'s value as `string` (line 1, column 7)";
  same_text "near miss: the value retyped is read" (outcome (map_made "Map<string, string>" "[\"a\", \"b\"]")) "ok";
  same_text "a pair of one item is refused: write `[key, value]`" (outcome (map_made "Map<string, i64>" "[\"a\"]"))
    "kava: type: `[...]` is an item of a Map<string, i64>'s source, and each is a pair written out: write `[key, value]` (line 1, column 7)";
  same_text "a pair held in a local is refused: write `[key, value]`"
    (outcome "const pair: string[] = [\"a\", \"b\"];\nconst m: Map<string, string> = new Map([pair]);\nconsole.log(m.size);\n")
    "kava: type: `pair` is an item of a Map<string, string>'s source, and each is a pair written out: write `[key, value]` (line 2, column 41)";
  same_text "a spread of pairs is refused: write the pairs, or add each"
    (outcome "const pairs: string[][] = [];\nconst m: Map<string, string> = new Map([...pairs]);\nconsole.log(m.size);\n")
    "kava: type: `...pairs` is the source of a Map<string, string>, which is made from its pairs written in place: write them, `new Map([[key, value], ...])`, or make it empty, `new Map()`, and add each with `set(key, value)` (line 2, column 44)";
  same_text "near miss: the pair written out is read" (outcome (map_made "Map<string, string>" "[\"a\", \"b\"]")) "ok";
  let source_refusal text map column =
    "kava: type: `" ^ text ^ "` is the source of a " ^ map ^ ", which is made from its pairs written in place: "
    ^ "write them, `new Map([[key, value], ...])`, or make it empty, `new Map()`, and add each with `set(key, value)` (line 2, column " ^ column ^ ")"
  in
  same_text "a Map as a typed Map's source is refused: write the pairs, or add each"
    (outcome "const other: Map<string, i64> = new Map();\nconst m: Map<string, i64> = new Map(other);\nconsole.log(m.size);\n")
    (source_refusal "other" "Map<string, i64>" "37");
  same_text "an array local as a typed Map's source is refused: write the pairs, or add each"
    (outcome "const pairs: string[][] = [[\"a\", \"b\"]];\nconst m: Map<string, string> = new Map(pairs);\nconsole.log(m.size);\n")
    (source_refusal "pairs" "Map<string, string>" "40");
  same_text "near miss: the Map made empty, each pair added, is read"
    (outcome "const m: Map<string, string> = new Map();\nm.set(\"a\", \"b\");\nconsole.log(m.size);\n") "ok";
  same_text "a typed parameter's Map source holds its keys too"
    (outcome "function f(m: Map<string, i64>): i64 {\n  return m.size;\n}\nconsole.log(f(new Map([[1, 2]])));\n")
    "kava: type: `1` is a number, and the Map<string, i64>'s key is string: a Map's key or a Set's item can't be a number: convert it: `String(1)` (line 4, column 14)";
  same_text "near miss: an untyped Map's source is untouched" (outcome "const m = new Map([[1, 2]]);\nconsole.log(m.size);\n") "ok";
  (* A Map or a Set made with no type and read through its local, where a
     typed one goes: the fix types the local, and the fix, written into
     the program, compiles (q174: it said to annotate the `new`, which
     kava can't read). *)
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
  same_text "a Map made with no type, passed by its local to a typed parameter: the suggested declaration"
    (outcome "function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconst m = new Map([[1, 2]]);\nconsole.log(f(m));\n")
    "kava: type: `m` has no known type (`new Map([...])` is an instance, whose types aren't proved yet), and `f`'s parameter `m` is Map<i64, i64>: type `m` where it is declared: `let m: Map<i64, i64> = ...` (line 5, column 15)";
  same_text "the Map's suggested declaration, written in, compiles"
    (fixed_by_its_suggestion ~declared:"const m = new Map([[1, 2]]);\n" ~rest:"function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconsole.log(f(m));\n") "ok";
  same_text "a Set's, given to a typed local, written in, compiles"
    (fixed_by_its_suggestion ~declared:"const s = new Set([1, 2]);\n" ~rest:"const t: Set<i64> = s;\nconsole.log(t.size);\n") "ok";
  same_text "near miss: a Map typed where it is declared is read"
    (outcome "function f(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconst m: Map<i64, i64> = new Map([[1, 2]]);\nconsole.log(f(m));\n") "ok"

(* ---- A typed Set's source not written in place: typed by its own type
   (an array or a Set of the item, a Map's keys() or values()), else
   refused beside the near miss its fix writes. ---- *)
let () =
  let set_from declared source = declared ^ "const s: Set<string> = new Set(" ^ source ^ ");\nconsole.log(s.size);\n" in
  let refusal text column =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items aren't known to be string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column " ^ column ^ ")"
  in
  let named_refusal text column =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items are i64, not string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column " ^ column ^ ")"
  in
  same_text "a string[] local as a Set<string>'s source is read" (outcome (set_from "const xs: string[] = [\"a\"];\n" "xs")) "ok";
  same_text "a Set<string> as a Set<string>'s source is read" (outcome (set_from "const t: Set<string> = new Set();\n" "t")) "ok";
  same_text "a Map's keys() as a Set's source is read" (outcome (set_from "const m: Map<string, i64> = new Map();\n" "m.keys()")) "ok";
  same_text "a Map's values() as a Set's source is read"
    (outcome "const m: Map<string, i64> = new Map();\nconst s: Set<i64> = new Set(m.values());\nconsole.log(s.size);\n") "ok";
  same_text "an i64[] local as a Set<string>'s source is refused: write the items, or add each"
    (outcome (set_from "const xs: i64[] = [1];\n" "xs")) (named_refusal "xs" "32");
  same_text "an untyped array local as a Set<string>'s source is refused: write the items, or add each"
    (outcome (set_from "const xs = [\"a\"];\n" "xs")) (refusal "xs" "32");
  same_text "a Map's values() of another type as a Set's source is refused: write the items, or add each"
    (outcome (set_from "const m: Map<i64, i64> = new Map();\n" "m.values()")) (named_refusal "m.values()" "32");
  same_text "near miss: the items written in place are read" (outcome "const s: Set<string> = new Set([\"a\"]);\nconsole.log(s.size);\n") "ok";
  same_text "near miss: the Set made empty, each item added, is read"
    (outcome "const xs: i64[] = [1];\nconst s: Set<string> = new Set();\nfor (const x of xs) {\n  s.add(String(x));\n}\nconsole.log(s.size);\n") "ok";
  same_text "near miss: an untyped Set's source is untouched" (outcome "const m = new Map();\nconst s = new Set(m.keys());\nconsole.log(s.size);\n") "ok"

(* ---- A Set's source is typed only by a type declared for it, never by a
   diagnostic: an iterator taken through a local, a branch or a
   reassignment is refused, though one branch is a Map<string, i64>'s
   keys(). ---- *)
let () =
  let maps = "const m: Map<string, i64> = new Map();\nconst n: Map<i64, i64> = new Map();\nconst c: boolean = true;\n" in
  let set_from lines source = maps ^ lines ^ "const s: Set<string> = new Set(" ^ source ^ ");\nconsole.log(s.size);\n" in
  let refusal text line =
    "kava: type: `" ^ text ^ "` is the source of a Set<string>, and its items aren't known to be string: "
    ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line " ^ line ^ ", column 32)"
  in
  same_text "an iterator local reassigned is refused" (outcome (set_from "let it = m.keys();\nit = n.values();\n" "it")) (refusal "it" "6");
  same_text "an iterator local reassigned in a function is refused"
    (outcome (set_from "let it = m.keys();\nfunction g() { it = n.values(); }\ng();\n" "it")) (refusal "it" "7");
  same_text "an iterator local reassigned in a loop is refused"
    (outcome (set_from "let it = m.keys();\nfor (const x of [1]) { it = n.values(); }\n" "it")) (refusal "it" "6");
  same_text "an iterator local of two branches is refused" (outcome (set_from "const it = c ? m.keys() : n.values();\n" "it")) (refusal "it" "5");
  same_text "two iterators at `?:` are refused" (outcome (set_from "" "c ? m.keys() : n.values()")) (refusal "c ? m.keys() : n.values()" "4");
  same_text "two iterators at `||` are refused" (outcome (set_from "" "m.keys() || n.values()")) (refusal "m.keys() || n.values()" "4");
  same_text "two iterators at `??` are refused" (outcome (set_from "" "m.keys() ?? n.values()")) (refusal "m.keys() ?? n.values()" "4");
  same_text "a function's iterator is refused" (outcome (set_from "function f() { return m.keys(); }\n" "f()")) (refusal "f()" "5");
  same_text "near miss: the iterator written in place is read" (outcome (set_from "" "m.keys()")) "ok";
  same_text "a Set of a Set<i64> as a Set<i64>'s source is read"
    (outcome "const t: Set<i64> = new Set();\nconst s: Set<i64> = new Set(new Set(t));\nconsole.log(s.size);\n") "ok";
  same_text "an i32[] as a Set<i64>'s source is refused, its items named"
    (outcome "const xs: i32[] = [1];\nconst s: Set<i64> = new Set(xs);\nconsole.log(s.size);\n")
    "kava: type: `xs` is the source of a Set<i64>, and its items are i32, not i64: write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)` (line 2, column 29)";
  same_text "near miss: the Set made empty, each item converted and added, is read"
    (outcome "const xs: i32[] = [1];\nconst s: Set<i64> = new Set();\nfor (const x of xs) {\n  s.add(toI64(x));\n}\nconsole.log(s.size);\n") "ok"

(* ---- A type argument on `new` (Steve 12-17: kava matches TypeScript
   here): `new Map<K, V>(...)` and `new Set<T>(...)` are made as the type
   written, at a typed place or none; a class's `new` takes none; the
   parser's own refusal, for plain JavaScript, is planted in
   test_compiler.ml. ---- *)
let () =
  same_text "the parser's refusal names JavaScript's reading" (Shared_refusal.refusal_text New_type_arguments)
    "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`";
  same_text "a Map made with its type, held by an untyped local, is read"
    (outcome "const m = new Map<string, i64>();\nm.set(\"a\", 1);\nconsole.log(m.size);\n") "ok";
  same_text "a Set made with its type from items in place is read" (outcome "const s = new Set<i64>([1, 2]);\nconsole.log(s.has(1));\n") "ok";
  same_text "the same type at a typed place is read" (outcome "const s: Set<i64> = new Set<i64>([1]);\nconsole.log(s.size);\n") "ok";
  same_text "a typed make passed to a typed parameter is read"
    (outcome "function count(m: Map<i64, i64>): i64 {\n  return m.size;\n}\nconsole.log(count(new Map<i64, i64>()));\n") "ok";
  same_text "another type at a typed place is refused, naming the type written"
    (outcome "const m: Map<i64, i64> = new Map<string, i64>();\nconsole.log(m.size);\n")
    "kava: type: `new Map()` is Map<string, i64>, and `m` is Map<i64, i64>: type `m` as `Map<string, i64>` (line 1, column 26)";
  same_text "a typed make's items are held to its type"
    (outcome "const s = new Set<i64>([\"a\"]);\nconsole.log(s.size);\n")
    "kava: type: `\"a\"` is string, and the Set<i64>'s item is i64: type the Set<i64>'s item as `string` (line 1, column 7)";
  same_text "a typed make's methods are held to its type"
    (outcome "const m = new Map<string, i64>();\nm.set(\"a\", \"b\");\nconsole.log(m.size);\n")
    "kava: type: `\"b\"` is string, and the Map<string, i64>'s value is i64: type the Map<string, i64>'s value as `string` (line 2, column 6)";
  same_text "a class's type argument on `new` is refused at its `<`"
    (outcome "class C {\n  n: i64 = 0;\n}\nconst c = new C<i64>();\nconsole.log(c.n);\n")
    "kava: a type argument on `new` is read for `Map`, `Set` and `Array`; an instance of `C` has its class's type, so write `new C(...)` (line 4, column 16)";
  same_text "near miss: the class's `new` with none is read" (outcome "class C {\n  n: i64 = 0;\n}\nconst c = new C();\nconsole.log(c.n);\n") "ok";
  same_text "near miss: the comparison in parentheses is read as JavaScript reads it" (outcome "const b = (new Set()) < 3;\nconsole.log(b);\n") "ok";
  same_text "near miss: at a typed place, the comparison is typing's to refuse" (outcome "const b: boolean = (new Set()) < 3;\nconsole.log(b);\n")
    "kava: type: `new Set()` and `3` are compared, but `new Set()` has no proved type: annotate where it comes from with its type (line 1, column 32)"

(* ---- An operator's two record types are one type in any field order
   (Kava_types.equal), as at every typed place; two other types it
   refuses, naming no conversion, since kava has none between them. ---- *)
let () =
  let program q_type q_value = "const p: { x: i64, y: i64 } = { x: 1, y: 2 };\nconst q: " ^ q_type ^ " = " ^ q_value ^ ";\nconsole.log(p === q);\n" in
  same_text "a record compared with its fields in another order is one type" (outcome (program "{ y: i64, x: i64 }" "{ y: 2, x: 1 }")) "ok";
  same_text "near miss: in the same order, read" (outcome (program "{ x: i64, y: i64 }" "{ x: 1, y: 2 }")) "ok";
  same_text "near miss: another record is refused, naming no conversion" (outcome (program "{ x: i64 }" "{ x: 1 }"))
    "kava: type: `p === q` compares { x: i64, y: i64 } and { x: i64 }, two types, and an operator takes two values of one type: give both values one type (line 3, column 13)";
  same_text "near miss: two numbers are still told their conversion"
    (outcome "const a: i64 = 1;\nconst b: number = 2;\nconsole.log(a < b);\n")
    "kava: type: `a < b` compares i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(a)`) (line 3, column 13)";
  (* A boolean beside a number: its suggested fix, a choice of 1 or 0, compiles. *)
  let coerced value = "function f(b: boolean): i64 {\n  const z = " ^ value ^ ";\n  return 1;\n}\nconsole.log(f(true));\n" in
  same_text "a boolean times a number is told the choice that makes it one" (outcome (coerced "b * 2"))
    "kava: type: `b * 2` multiplies boolean and number, and a boolean is no number: write `(b ? 1 : 0)` (line 2, column 13)";
  same_text "near miss: the boolean on the right is the one named" (outcome (coerced "2 * b"))
    "kava: type: `2 * b` multiplies number and boolean, and a boolean is no number: write `(b ? 1 : 0)` (line 2, column 15)";
  same_text "near miss: the suggested fix compiles" (outcome (coerced "(b ? 1 : 0) * 2")) "ok"

(* ---- A string or template literal in typed code is a `string`: a local
   it starts infers string, and a comparison with a number is refused,
   beside the fix that converts one side; in untyped code it stays
   JavaScript's. ---- *)
let () =
  let typed body = "function f(n: i64): i64 {\n" ^ body ^ "  return n;\n}\nconsole.log(f(1));\n" in
  same_text "a local a string literal starts infers string" (outcome (typed "  let t = \"\";\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same_text "near miss: a string written to it is read" (outcome (typed "  let t = \"\";\n  t = \"a\";\n")) "ok";
  same_text "a local a template literal starts infers string" (outcome (typed "  let t = `a${n}`;\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same_text "a string literal compared with a number is refused" (outcome (typed "  console.log(\"1\" === 1);\n"))
    "kava: type: `\"1\" === 1` compares string and number: convert one (`String(1)`) (line 2, column 19)";
  same_text "near miss: the fix, one side converted, compiles" (outcome (typed "  console.log(\"1\" === String(1));\n")) "ok";
  same_text "near miss: the number on the left is the one converted" (outcome (typed "  console.log(n !== \"1\");\n"))
    "kava: type: `n !== \"1\"` compares i64 and string: convert one (`String(n)`) (line 2, column 15)";
  same_text "near miss: that fix compiles" (outcome (typed "  console.log(String(n) !== \"1\");\n")) "ok";
  same_text "near miss: in arithmetic a string and a number name no conversion" (outcome (typed "  console.log(\"1\" * n);\n"))
    "kava: type: `\"1\" * n` multiplies string and i64, two types, and an operator takes two values of one type: give both values one type (line 2, column 19)";
  same_text "a template literal compared with a number is refused" (outcome (typed "  console.log(`${n}` !== 1);\n"))
    "kava: type: `a template !== 1` compares string and number: convert one (`String(1)`) (line 2, column 22)";
  same_text "near miss: in untyped code, the comparison is JavaScript's" (outcome "console.log(\"1\" === 1);\nlet t = \"\";\nt = 1;\nconsole.log(t);\n") "ok";
  same_text "a string literal's length is a typed i64" (outcome (typed "  console.log(\"abc\".length + 0.5);\n"))
    "kava: type: `\"abc\".length + 0.5` adds i64 and number, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: convert one (`toNumber(\"abc\".length)`) (line 2, column 20)";
  same_text "near miss: in untyped code, its length is JavaScript's" (outcome "console.log(\"abc\".length + 0.5);\n") "ok";
  same_text "a string literal ordered against a number is refused" (outcome (typed "  console.log(\"a\" < n);\n"))
    "kava: type: `\"a\" < n` compares string and i64: convert one (`String(n)`) (line 2, column 19)";
  same_text "near miss: the fix, the number converted, compiles" (outcome (typed "  console.log(\"a\" < String(n));\n")) "ok";
  same_text "a string literal subtracted is refused, naming no conversion" (outcome (typed "  console.log(\"a\" - 1);\n"))
    "kava: type: `\"a\" - 1` subtracts string and number, two types, and an operator takes two values of one type: give both values one type (line 2, column 19)";
  same_text "near miss: a string literal plus a number concatenates" (outcome (typed "  console.log(\"a\" + n);\n")) "ok";
  same_text "String(n) compared with a number is refused" (outcome (typed "  console.log(String(n) === 1);\n"))
    "kava: type: `String(n) === 1` compares string and number: convert one (`String(1)`) (line 2, column 15)";
  same_text "near miss: String(n) compared with a string compiles" (outcome (typed "  console.log(String(n) === \"1\");\n")) "ok";
  same_text "a local String(n) starts infers string" (outcome (typed "  let t = String(n);\n  t = 1;\n"))
    "kava: type: `1` is an integer literal, and `t` is string, the type its declaration at line 2 gave it: write the value to a local of its own (line 3, column 3)";
  same_text "typeof's answer compared with a number is refused" (outcome (typed "  console.log(typeof n === 1);\n"))
    "kava: type: `typeof n === 1` compares string and number: convert one (`String(1)`) (line 2, column 15)";
  same_text "near miss: typeof's answer compared with a string compiles" (outcome (typed "  console.log(typeof n === \"number\");\n")) "ok";
  same_text "typeof's answer compared with a string it never answers is refused" (outcome (typed "  console.log(typeof n === \"numbr\");\n"))
    "kava: type: `typeof n === \"numbr\"` is always false: `typeof` never answers \"numbr\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 15)";
  same_text "the string first, and with !==, is refused too" (outcome (typed "  console.log(\"numbr\" !== typeof n);\n"))
    "kava: type: `\"numbr\" !== typeof n` is always true: `typeof` never answers \"numbr\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 23)";
  same_text "near miss: an answer, the string first, with !==, compiles" (outcome (typed "  console.log(\"bigint\" !== typeof n);\n")) "ok";
  same_text "a template with no substitution is a written string too" (outcome (typed "  console.log(typeof n === `symbol`);\n"))
    "kava: type: `typeof n === a template` is always false: `typeof` never answers \"symbol\"; its answers are \"bigint\", \"boolean\", \"function\", \"number\", \"object\", \"string\", \"undefined\" (line 2, column 15)";
  same_text "near miss: a string held in a local is not read" (outcome (typed "  const s = \"numbr\";\n  console.log(typeof n === s);\n")) "ok";
  same_text "near miss: in untyped code, typeof compares with any string as JavaScript's" (outcome "let n = 1;\nconsole.log(typeof n === \"numbr\", \"numbr\" !== typeof n);\n") "ok";
  same_text "near miss: in untyped code, String(n) and typeof compare as JavaScript's" (outcome "let n = 1;\nconsole.log(String(n) === 1, typeof n === 1);\n") "ok";
  same_text "a string literal passed to an i64 parameter is refused"
    (outcome "function h(a: i64): i64 {\n  return a;\n}\nconsole.log(h(\"a\"));\n")
    "kava: type: `\"a\"` is string, and `h`'s parameter `a` is i64: type `h`'s parameter `a` as `string` (line 4, column 14)";
  same_text "a string literal's length divided is refused, as a typed string's is" (outcome (typed "  console.log(\"ab\".length / 2);\n"))
    "kava: type: `\"ab\".length / 2` divides i64s, and its answer is a fraction: write `divTrunc(\"ab\".length, 2)`, or convert both (`toNumber`) (line 2, column 19)";
  check "a string literal's length times a big literal is read, and its overflow trap is recorded"
    (outcome (typed "  console.log(\"ab\".length * 3000000000);\n") = "ok"
     && List.exists (fun (trap : Trap.t) -> match trap.operation with Integer_trap (Overflow, I64) -> trap.position.line = 2 | _ -> false)
          (traps (typed "  console.log(\"ab\".length * 3000000000);\n")))

let () =
  Printf.printf "TYPING WALK: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
