(* The x86 lowering (x86/lowering/: Walk, Ir, Select, Allocate), held by
   plants compiled to executables and run: what each prints and its exit
   code, against what JavaScript prints (the expected texts are written
   here by hand from LANGUAGE.md's rules). Each refused form sits beside
   an accepted near miss. The X2 design's step-3 plants: every boolean
   producer printed through `===` with true and false (the 0-or-1 rule by
   construction), INT32_MIN % -1 (0, where a 32-bit idiv faults), the
   bitwise operators' 32-bit words, evaluation order, register pressure
   past the allocatable registers (spills), a switch's fall-through. Step
   4's: recursion, stack arguments, values live across calls (callee-saved
   and split), a function's saved registers, .bss globals, a trap's place
   in a function.
   Its line: `X86 LOWERING: N of N cases`. *)

let failures = ref 0
let checks = ref 0

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %S\n  expected %S\n" what got expected
  end

(* [text] compiled and run: its stdout and stderr, then [exit n]; or the
   lowering's refusal text. *)
let ran ?heap_cap ?poison ?(arguments = []) text =
  match X86_lowering.Program_executable.compiled ?heap_cap ?poison ~file:"plant.kava" text with
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused r -> X86_lowering.Program_executable.refusal_text r
  | Compiled { bytes; _ } ->
      let exe = Filename.temp_file "x86-plant" "" in
      Sys.remove exe;
      Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o755 exe (fun o -> output_string o bytes);
      let out = exe ^ ".out" in
      let code = Sys.command (Filename.quote_command exe arguments ~stdout:out ~stderr:out) in
      let printed = In_channel.with_open_bin out In_channel.input_all in
      Sys.remove exe;
      Sys.remove out;
      Printf.sprintf "%s[exit %d]" printed code

let refused_with text what =
  let got = ran text in
  let prefix = "not compiled yet: " ^ what ^ ";" in
  if String.length got >= String.length prefix && String.sub got 0 (String.length prefix) = prefix then prefix else got

(* Strings (the X3 design's step 3): every piece of a `+`, `+=`, a
   length in UTF-16 units, === and the code-unit order (the surrogate case
   both ways), a string's truth and a conditional; and the heap's
   out-of-memory stop, a heap of 64 KiB filled by doubling a string. *)
let () =
  check "strings: pieces, +=, length, ===, order, truth"
    (ran
       "function main(): void {\n  const n: i64 = 1234;\n  let a: string = \"F(\" + n + \"): \";\n  a += \"x\";\n  a += true;\n\
        console.log(a, a.length, \"é€😀\".length, \"a\" === \"a\", \"ab\" !== \"ab\");\n\
        console.log(\"ab\" < \"abc\", \"\" < \"𐀀\", \"𐀀\" < \"\", \"z\" > \"é\");\n\
        const e: string = \"\";\n  console.log(e ? \"full\" : \"empty\");\n}\nmain();")
    "F(1234): xtrue 14 4 true false\ntrue false true false\nempty\n[exit 0]";
  check "the heap's cap reached: kava's out-of-memory stop, exit 1"
    (ran ~heap_cap:65536L "let s: string = \"ab\";\nconsole.log(\"before\");\nwhile (s.length < 1000000) s = s + s;\nconsole.log(s.length);")
    ("before\n" ^ Stop_texts.out_of_memory ^ "[exit 1]");
  (* The x86 string review's finding: `||` and `&&` answer an operand, so
     one of strings or integers is refused (it printed a boolean). *)
  check "refused: a logical of strings"
    (refused_with "const e: string = \"\";\nconsole.log(e || \"fallback\");" "a logical of something other than booleans (its answer an operand: X3)")
    "not compiled yet: a logical of something other than booleans (its answer an operand: X3);";
  check "refused: a logical of integers"
    (refused_with "const n: i64 = 0;\nconst m: i64 = 7;\nconsole.log(n || m);" "a logical of something other than booleans (its answer an operand: X3)")
    "not compiled yet: a logical of something other than booleans (its answer an operand: X3);";
  check "near miss: a logical of booleans" (ran "const a: boolean = false;\nconst b: boolean = true;\nconsole.log(a || b, a && b);") "true false\n[exit 0]";
  check "near miss: under the cap, the doubled string's length" (ran ~heap_cap:65536L "let s: string = \"ab\";\nwhile (s.length < 1000) s = s + s;\nconsole.log(s.length);") "1024\n[exit 0]"

(* Arrays (the X3 design's step 4): fib's addInto (a read, a store, a
   push past the end), a for-of, a boolean[]'s bytes and the append rule,
   growth through several classes, and a string[]'s join; and each item
   check's trap, its census message and exit 1. *)
let () =
  check "arrays: addInto, for-of, booleans, growth, join" (ran "function addInto(a: i64[], b: i64[]): void {\n  let carry: i64 = 0;\n  for (let i: i64 = 0; i < b.length; i++) {\n    const s: i64 = a[i] + b[i] + carry;\n    carry = s >= 10 ? 1 : 0;\n    a[i] = s - carry * 10;\n  }\n  if (carry > 0) a.push(carry);\n}\nfunction digits(a: i64[]): string {\n  const out: string[] = [];\n  for (const d of a) out.push(\"\" + d);\n  return out.join(\"\");\n}\nfunction main(): void {\n  let lo: i64[] = [9, 9];\n  let hi: i64[] = [1, 0];\n  addInto(lo, hi);\n  console.log(digits(lo), lo.length);\n  const flags: boolean[] = [true, false];\n  flags.push(true);\n  flags[3] = false;\n  let n: i64 = 0;\n  for (const f of flags) if (f) n++;\n  console.log(n, flags.length, flags[2], flags[3]);\n  const grow: i64[] = [];\n  for (let k: i64 = 0; k < 20; k++) grow.push(k * k);\n  let sum: i64 = 0;\n  for (const g of grow) sum += g;\n  console.log(sum, grow[19], grow.length);\n  const words: string[] = [\"a\", \"é\", \"😀\"];\n  words[1] = \"b\";\n  console.log(words.join(\"-\"), words.join(\"\"), words.length);\n}\nmain();\n") "001 3\n2 4 true false\n2470 361 20\na-b-😀 ab😀 3\n[exit 0]";
  check "an item read past the length traps"
    (ran "const xs: i64[] = [1, 2];\nconsole.log(xs[1]);\nconsole.log(xs[2]);")
    "2\nkava: item read outside the array: `[]` (plant.kava, line 3, column 15)\n[exit 1]";
  check "an item stored past the length traps; at the length it appends"
    (ran "const xs: i64[] = [1];\nxs[1] = 5;\nconsole.log(xs.length, xs[1]);\nxs[3] = 7;")
    "2 5\nkava: item stored outside the array: `[]` (plant.kava, line 4, column 3)\n[exit 1]"

(* fib's step 6 (the X3 design): process.argv, Number(s) by the scoped
   grammar under toI32 (its trap printing the value, its stop kava's
   text), and a string's slice (negative and clamped ends, a walk past a
   4-byte character, the cut inside a pair stopping with kava's text). *)
let () =
  let number = "const N: i32 = 7;\nconst n: i64 = process.argv.length > 2 ? toI32(Number(process.argv[2])) | 0 : N;\nconsole.log(\"n\", n);\n" in
  let said arguments = ran ~arguments number in
  check "Number(s): digits, a sign, spaces, empty, none" (String.concat "|" (List.map said [ [ "42" ]; [ " -7 " ]; [ "" ]; [ "+3" ]; [ "-0" ]; [] ])) "n 42\n[exit 0]|n -7\n[exit 0]|n 0\n[exit 0]|n 3\n[exit 0]|n 0\n[exit 0]|n 7\n[exit 0]";
  check "toI32 of a Number past i32 traps, its value printed" (said [ "3000000000" ]) "kava: toI32 of 3000000000 traps: no i32 holds it (plant.kava, line 2, column 42)\n[exit 1]";
  check "Number of text outside the grammar stops with kava's text" (said [ "1e3" ]) (Stop_texts.number_of_text ^ "\n[exit 1]");
  check "near miss: fifteen digits read, sixteen stop" (String.concat "|" (List.map said [ [ "123456789012345" ]; [ "1234567890123456" ] ])) ("kava: toI32 of 123456789012345 traps: no i32 holds it (plant.kava, line 2, column 42)\n[exit 1]|" ^ Stop_texts.number_of_text ^ "\n[exit 1]");
  check "a string's slice" (ran "function main(): void {\n  const s: string = \"hello world\";\n  const n: i64 = s.length;\n  console.log(s.slice(0, 5), s.slice(6, n), s.slice(-5, n), s.slice(3, 1) + \"|\", s.slice(-100, 100));\n  const u: string = \"aé😀b\";\n  const m: i64 = u.length;\n  console.log(u.slice(0, 2), u.slice(2, 4), u.slice(1, m), u.slice(4, 5), u.slice(m - 1, m));\n  const digits: string = \"354224848179261915075\";\n  const d: i64 = digits.length;\n  console.log(digits.slice(d - 12, d), digits.slice(0, 20));\n  console.log(u.slice(0, 3));\n}\nmain();\n")
    ("hello world world | hello world\naé 😀 é😀b b b\n179261915075 35422484817926191507\n" ^ Stop_texts.slice_inside_pair ^ "\n[exit 1]")
;
  (* argv's bytes read as node reads them: each sequence that is not
     well-formed UTF-8 becomes one U+FFFD per maximal subpart (a lone lead,
     a cut 4-byte sequence, a surrogate's three bytes, an overlong pair), so
     a slice never walks past the string's bytes (the step-6 review). *)
  let shown = ran ~arguments:[ "\xf0"; "a\xf0\x9f\x98"; "\xed\xa0\x80"; "\xc0\xaf"; "\xe2\x82x"; "\xf0\x9f\x98\x80\xc3\xa9" ]
    "const a: string[] = process.argv;\nfor (let k: i64 = 2; k < a.length; k++) {\n  const s: string = a[k];\n  console.log(s.length, s, s.slice(0, 2) + \"|\");\n}\n" in
  let r = "\xef\xbf\xbd" in
  check "argv that is not UTF-8: one U+FFFD per maximal subpart" shown
    (String.concat "" [ "1 "; r; " "; r; "|\n"; "2 a"; r; " a"; r; "|\n"; "3 "; r; r; r; " "; r; r; "|\n"; "2 "; r; r; " "; r; r; "|\n"; "2 "; r; "x "; r; "x|\n"; "3 😀é 😀|\n"; "[exit 0]" ])

(* X3's step 5: a loop Loop_spans proves is placed twice, its span test
   choosing the fast copy (no item check) or the loop as it was. A span
   inside every array runs the fast copy; one past an array's length (a
   store at the length then appends) or from below 0 runs the checked copy,
   which traps at the same item with the same message. *)
let () =
  let span last = ran ("function f(a: i64[], b: i64[], n: i64, start: i64): i64 {\n  let s: i64 = 0;\n  for (let i: i64 = start; i < n; i++) {\n    s = s + a[i];\n    b[i] = s;\n  }\n  return s;\n}\nconst a: i64[] = [1, 2, 3, 4];\nconst b: i64[] = [0, 0, 0];\nconsole.log(f(a, b, 3, 0), b[0], b[1], b[2], b.length);\nconsole.log(f(a, b, 4, 0), b.length, b[3]);\n" ^ last) in
  check "a proved loop: the fast copy, then a span past b's length appending"
    (span "")
    "6 1 3 6 3\n10 4 10\n[exit 0]";
  check "a span past a's length: the checked copy traps at the item"
    (span "const c: i64[] = [5];\nconsole.log(f(c, b, 2, 0));\n")
    "6 1 3 6 3\n10 4 10\nkava: item read outside the array: `[]` (plant.kava, line 4, column 14)\n[exit 1]";
  check "a span from below 0: the checked copy traps at the item"
    (span "console.log(f(a, b, 2, -1));\n")
    "6 1 3 6 3\n10 4 10\nkava: item read outside the array: `[]` (plant.kava, line 4, column 14)\n[exit 1]"


(* X3's step 7, numbers: IEEE's arithmetic, JavaScript's comparisons and
   truth (NaN and -0), an i32 widened, toNumber, number locals, arguments,
   results, a global, items, a conditional and steps; printed through ===
   until a number's text (step 8). The second program holds more doubles
   live than the SSE registers (spills), doubles live across calls (no
   SSE register is saved across one), eight number arguments (two on the
   stack) and recursion. *)
let () =
  check "numbers: arithmetic, comparisons, truth, items, NaN and -0"
    (ran "function f(x: number, y: number): number { return x * y + 0.5; }\nlet a: number = 0.1;\nlet b: number = 0.2;\nconst s: number = a + b;\nconsole.log(s === 0.30000000000000004, s > 0.3, s < 0.3, s !== s);\nconst n: number = NaN;\nconsole.log(n === n, n !== n, n < 1, n >= 1, n > 1, n <= 1);\nconst z: number = -0;\nconsole.log(z === 0, 1 / z < 0, z / 0 !== z / 0, -z === 0, 1 / -z > 0);\nconsole.log(f(3, 4) === 12.5, f(1e308, 10) === Infinity);\nlet k: i32 = 3;\nconst w: number = k + 0.25;\nconsole.log(w === 3.25, w > k);\nconst t: i64 = 7;\nconsole.log(toNumber(t) / 2 === 3.5);\nif (n) console.log(\"nan true\"); else console.log(\"nan false\");\nif (z) console.log(\"z true\"); else console.log(\"z false\");\nif (w) console.log(\"w true\");\nconst xs: number[] = [1.5, 2.5];\nxs.push(3.5);\nlet sum: number = 0;\nfor (const v of xs) sum = sum + v;\nconsole.log(sum === 7.5, xs.length, xs[2] === 3.5);\nconst c: number = sum > 1 ? sum : -1;\nconsole.log(c === 7.5);\n")
    "true true false false\nfalse true false false false false\ntrue true true true true\ntrue true\ntrue true\ntrue\nnan false\nz false\nw true\ntrue 3 true\ntrue\n[exit 0]";
  check "numbers: spills, calls, stack arguments, a global, recursion"
    (ran "let g: number = 0.5;\nfunction bump(x: number): number { g = g + x; return g; }\nfunction many(a: number, b: number, c: number, d: number, e: number, f: number, h: number, i: number): number {\n  return a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * f + 7 * h + 8 * i;\n}\nfunction fact(n: number): number { return n <= 1 ? 1 : n * fact(n - 1); }\nlet v0: number = 1.5; let v1: number = 2.5; let v2: number = 3.5; let v3: number = 4.5;\nlet v4: number = 5.5; let v5: number = 6.5; let v6: number = 7.5; let v7: number = 8.5;\nlet v8: number = 9.5; let v9: number = 10.5; let v10: number = 11.5; let v11: number = 12.5;\nlet v12: number = 13.5; let v13: number = 14.5; let v14: number = 15.5; let v15: number = 16.5;\nlet v16: number = 17.5;\nconst before: number = bump(1);\nconst total: number = v0 + v1 + v2 + v3 + v4 + v5 + v6 + v7 + v8 + v9 + v10 + v11 + v12 + v13 + v14 + v15 + v16;\nconsole.log(total === 161.5, before === 1.5, g === 1.5);\nlet acc: number = 0;\nfor (let i: i32 = 0; i < 10; i++) {\n  acc = acc + bump(0.25) * v16 - v0;\n}\nconsole.log(acc > 0, g === 4, acc === 10 * 0 + 0 || acc > 0);\nconsole.log(many(1, 2, 3, 4, 5, 6, 7, 8) === 204, many(v0, v1, v2, v3, v4, v5, v6, v7) === 1 * 1.5 + 2 * 2.5 + 3 * 3.5 + 4 * 4.5 + 5 * 5.5 + 6 * 6.5 + 7 * 7.5 + 8 * 8.5);\nconsole.log(fact(20) === 2432902008176640000, fact(171) === Infinity);\n")
    "true true true\ntrue true true\ntrue true\ntrue true\n[exit 0]"


(* toI32 and toI64 of a number (X3 step 7): truncated and checked, two
   branches to one stub (its double unequal: a fraction; past the type's
   range, which NaN and the infinities are too, truncated to 2^63's bits),
   the stub writing the number's text (rt.number_text, then
   rt.trap_string); -0 gives 0. *)
let () =
  check "toI32 and toI64 of numbers that fit, -0 as 0"
    (ran "const a: number = 3;\nconst b: number = -0;\nconst c: number = 2147483647;\nconst big: number = 9007199254740991;\nconsole.log(toI32(a), toI32(b), toI32(c), toI64(big), toI64(-big), toI32(a * 0.5 + 0.5));\n")
    "3 0 2147483647 9007199254740991 -9007199254740991 2\n[exit 0]";
  let trapped name x = ran (Printf.sprintf "const x: number = %s;\nconsole.log(%s(x));\n" x name) in
  check "toI32 and toI64 of numbers no integer type holds: each trap writes the number's text"
    (String.concat "|" [ trapped "toI32" "1.5"; trapped "toI32" "NaN"; trapped "toI32" "-2147483649"; trapped "toI32" "Infinity"; trapped "toI64" "9007199254740992"; trapped "toI64" "-1e300"; trapped "toI32" "2147483647.5" ])
    (String.concat "|"
       [ "kava: toI32 of 1.5 traps: no i32 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI32 of NaN traps: no i32 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI32 of -2147483649 traps: no i32 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI32 of Infinity traps: no i32 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI64 of 9007199254740992 traps: no i64 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI64 of -1e+300 traps: no i64 holds it (plant.kava, line 2, column 13)\n[exit 1]";
         "kava: toI32 of 2147483647.5 traps: no i32 holds it (plant.kava, line 2, column 13)\n[exit 1]" ])


(* Math of numbers (X3 step 7) by SSE2 alone: floor, ceil, round, trunc
   and abs over the edges (each half, 0.49999999999999994, -0, 2^52's
   neighbours, the infinities, NaN), min and max over every pair of 0, -0,
   1, -1, NaN and the infinities (1 / x showing -0's sign), and sqrt; the
   expected text is JavaScript's. *)
let () =
  check "Math of numbers: the roundings, abs, min, max and sqrt at their edges"
    (ran "const xs: number[] = [0.5, -0.5, 1.5, -1.5, 2.5, -2.5, 0.49999999999999994, -0.49999999999999994, -0, 0, 0.3, -0.3, 4503599627370495.5, -4503599627370495.5, 4503599627370497, 1e300, -1e300, Infinity, -Infinity, NaN, 2.7, -2.7];\nfor (const x of xs) console.log(x, Math.floor(x), Math.ceil(x), Math.round(x), Math.trunc(x), Math.abs(x));\nconst ys: number[] = [0, -0, 1, -1, NaN, Infinity, -Infinity];\nfor (const a of ys) { let line: string = \"\"; for (const b of ys) line = line + \" \" + Math.min(a, b) + \"/\" + Math.max(a, b) + \"/\" + (1 / Math.min(a, b)) + \"/\" + (1 / Math.max(a, b)); console.log(line); }\nconsole.log(Math.sqrt(2), Math.sqrt(-1), Math.sqrt(-0), Math.min(3, Math.min(1.5, 2)), Math.max(-1, Math.max(-0.5, -3)));\n")
    "0.5 0 1 1 0 0.5\n-0.5 -1 -0 -0 -0 0.5\n1.5 1 2 2 1 1.5\n-1.5 -2 -1 -1 -1 1.5\n2.5 2 3 3 2 2.5\n-2.5 -3 -2 -2 -2 2.5\n0.49999999999999994 0 1 0 0 0.49999999999999994\n-0.49999999999999994 -1 -0 -0 -0 0.49999999999999994\n-0 -0 -0 -0 -0 0\n0 0 0 0 0 0\n0.3 0 1 0 0 0.3\n-0.3 -1 -0 -0 -0 0.3\n4503599627370495.5 4503599627370495 4503599627370496 4503599627370496 4503599627370495 4503599627370495.5\n-4503599627370495.5 -4503599627370496 -4503599627370495 -4503599627370495 -4503599627370495 4503599627370495.5\n4503599627370497 4503599627370497 4503599627370497 4503599627370497 4503599627370497 4503599627370497\n1e+300 1e+300 1e+300 1e+300 1e+300 1e+300\n-1e+300 -1e+300 -1e+300 -1e+300 -1e+300 1e+300\nInfinity Infinity Infinity Infinity Infinity Infinity\n-Infinity -Infinity -Infinity -Infinity -Infinity Infinity\nNaN NaN NaN NaN NaN NaN\n2.7 2 3 3 2 2.7\n-2.7 -3 -2 -3 -2 2.7\n 0/0/Infinity/Infinity 0/0/-Infinity/Infinity 0/1/Infinity/1 -1/0/-1/Infinity NaN/NaN/NaN/NaN 0/Infinity/Infinity/0 -Infinity/0/0/Infinity\n 0/0/-Infinity/Infinity 0/0/-Infinity/-Infinity 0/1/-Infinity/1 -1/0/-1/-Infinity NaN/NaN/NaN/NaN 0/Infinity/-Infinity/0 -Infinity/0/0/-Infinity\n 0/1/Infinity/1 0/1/-Infinity/1 1/1/1/1 -1/1/-1/1 NaN/NaN/NaN/NaN 1/Infinity/1/0 -Infinity/1/0/1\n -1/0/-1/Infinity -1/0/-1/-Infinity -1/1/-1/1 -1/-1/-1/-1 NaN/NaN/NaN/NaN -1/Infinity/-1/0 -Infinity/-1/0/-1\n NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN NaN/NaN/NaN/NaN\n 0/Infinity/Infinity/0 0/Infinity/-Infinity/0 1/Infinity/1/0 -1/Infinity/-1/0 NaN/NaN/NaN/NaN Infinity/Infinity/0/0 -Infinity/Infinity/0/0\n -Infinity/0/0/Infinity -Infinity/0/0/-Infinity -Infinity/1/0/1 -Infinity/-1/0/-1 NaN/NaN/NaN/NaN -Infinity/Infinity/0/0 -Infinity/-Infinity/0/0\n1.4142135623730951 NaN -0 1.5 -0.5\n[exit 0]"


(* A number's % (X3 step 7, Runtime's rt.remainder on x87's fprem): every
   pair of 15 numbers (signs, 0 and -0, the infinities, NaN, 1e300 against
   5e-324, so fprem's passes repeat), each zero's sign shown, and %=; the
   expected text is JavaScript's. *)
let () =
  check "a number's %: every pair of signs, zeros, infinities, NaN and far exponents"
    (ran "const vs: number[] = [5.5, -5.5, 0, -0, 1, -1, 2.5, 1e300, -1e300, 5e-324, Infinity, -Infinity, NaN, 0.1, 3];\nfor (const a of vs) { let line: string = \"\"; for (const b of vs) { const r: number = a % b; line = line + \" \" + r + (r === 0 ? (1 / r > 0 ? \"+\" : \"-\") : \"\"); } console.log(line); }\nlet m: number = 17.25;\nm %= 5;\nconsole.log(m);\n")
    " 0+ 0+ NaN NaN 0.5 0.5 0.5 5.5 5.5 0+ 5.5 5.5 NaN 0.0999999999999997 2.5\n 0- 0- NaN NaN -0.5 -0.5 -0.5 -5.5 -5.5 0- -5.5 -5.5 NaN -0.0999999999999997 -2.5\n 0+ 0+ NaN NaN 0+ 0+ 0+ 0+ 0+ 0+ 0+ 0+ NaN 0+ 0+\n 0- 0- NaN NaN 0- 0- 0- 0- 0- 0- 0- 0- NaN 0- 0-\n 1 1 NaN NaN 0+ 0+ 1 1 1 0+ 1 1 NaN 0.09999999999999995 1\n -1 -1 NaN NaN 0- 0- -1 -1 -1 0- -1 -1 NaN -0.09999999999999995 -1\n 2.5 2.5 NaN NaN 0.5 0.5 0+ 2.5 2.5 0+ 2.5 2.5 NaN 0.09999999999999987 2.5\n 1.5 1.5 NaN NaN 0+ 0+ 0+ 0+ 0+ 0+ 1e+300 1e+300 NaN 0.00011215964963492975 0+\n -1.5 -1.5 NaN NaN 0- 0- 0- 0- 0- 0- -1e+300 -1e+300 NaN -0.00011215964963492975 0-\n 5e-324 5e-324 NaN NaN 5e-324 5e-324 5e-324 5e-324 5e-324 0+ 5e-324 5e-324 NaN 5e-324 5e-324\n NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN\n NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN\n NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN NaN\n 0.1 0.1 NaN NaN 0.1 0.1 0.1 0.1 0.1 0+ 0.1 0.1 NaN 0+ 0.1\n 3 3 NaN NaN 0+ 0+ 0.5 3 3 0+ 3 3 NaN 0.09999999999999984 0+\n2.25\n[exit 0]"


(* console.log's format directives (the step 8 review): node formats by a
   first string when more arguments follow; x86 refuses a directive by
   name, and writes every other `%` as it is (the x86 tests' two
   programs; their expected text is node's). The review's gaps too: an
   untyped number literal as a string's piece, String's argument and a
   truth. *)
let () =
  check "a % that is no directive is written as it is"
    (ran "// A `%` console.log doesn't read as a format directive: alone (node\n// formats only when more arguments follow), at the string's end, or before\n// a letter node doesn't read. A directive with arguments after it stops by\n// name (x86/tests/refused/console-format.kava).\nconsole.log(\"%s %d 100%\");\nconsole.log(\"100%\", 3);\nconsole.log(\"50% off\", \"today\");\nconsole.log(\"%x %y %\", 1);\nconsole.log(5, \"%s\", 6);\nconst p: string = \"%\";\nconsole.log(p + \"z\", p);\n")
    "%s %d 100%\n100% 3\n50% off today\n%x %y % 1\n5 %s 6\n%z %\n[exit 0]";
  check "refused: a format directive in a literal first, an argument after it"
    (String.concat "|"
       [ refused_with "console.log(\"x%sy\", 3);" "console.log format directives (`%`)";
         refused_with "console.log(\"before\", \"%s\");\nconsole.log(\"x\" + \"%d\", 2.5);" "console.log format directives (`%`)" ])
    "not compiled yet: console.log format directives (`%`);|not compiled yet: console.log format directives (`%`);";
  check "an untyped number literal as a piece, String's argument and a truth"
    (ran "console.log(\"a\" + 1.5, String(-0), \"\" + 2 / 4);\nif (-0) console.log(\"yes\"); else console.log(\"no\");")
    "a1.5 0 0.5\nno\n[exit 0]"


(* Templates and a switch on a string (X3): a template's first text, then
   each substitution's piece by kava's piece rule (a number's text, -0
   "0"), in order; a string discriminant's cases compared by text, with
   fall-through and a default. *)
let () =
  check "a template's pieces, and a switch on a string"
    (ran "const n: i64 = 7;\nconst name: string = \"kava\";\nconst half: number = 0.5;\nconsole.log(`n is ${n}, ${name}!`, `${half * 3}|${n > 3}|${-0}|`, `plain`, `${name}`);\nfunction kind(s: string): string {\n  switch (s) {\n    case \"a\": return \"first\";\n    case \"b\":\n    case \"c\": return \"second or third\";\n    default: return \"other\";\n  }\n}\nconsole.log(kind(\"a\"), kind(\"c\"), kind(\"zz\"), kind(\"\"));\n")
    "n is 7, kava! 1.5|true|0| plain kava\nfirst second or third other other\n[exit 0]";
  check "refused: a switch on a number" (refused_with "const x: number = 1.5;\nswitch (x) { case 1.5: console.log(1); }" "a `switch` on something other than an integer or a string")
    "not compiled yet: a `switch` on something other than an integer or a string;"


(* X3 step 10's first part: a growth frees its old items block (when it is
   a block of its own), and rt.allocate hands a freed block of its class
   out again. 100 arrays each grown to 4096 items take about 12.8 MB
   without the frees and about 6.5 MB with them (each array's last block
   is kept: its record has no free yet), so a 10 MB heap holds the run;
   a literal's inline room is never freed. *)
let () =
  check "a growth's old items block freed and handed out again"
    (ran ~heap_cap:10_000_000L
       "function grown(n: i64): i64 {\n  const xs: i64[] = [];\n  for (let i: i64 = 0; i < n; i++) xs.push(i);\n  return xs.length + xs[n - 1];\n}\nlet total: i64 = 0;\nfor (let k: i64 = 0; k < 100; k++) total = total + grown(4096);\nconst lit: i64[] = [1, 2, 3];\nfor (let i: i64 = 0; i < 100; i++) lit.push(i);\nconsole.log(total, lit.length, lit[2], lit[102]);\n")
    "819100 103 3 99\n[exit 0]"


(* X3 step 10's counts (String_counts, x86 keeping no slots): every string
   a pass makes is freed by its count, so 100,000 passes of each counting
   point run in a heap of 1 MB, where a leak of one 16-byte block a pass
   would need 1.6 MB: a Holding local overwritten and at its scope's end,
   a call's answer used and dropped at its statement's end, x86's own
   pieces and a template's joins, a string item overwritten, a global given
   a new value, a function's return (its Holding local released), an Owned
   conditional, String(n), a slice, a join, a switch's held discriminant,
   a continue and a break past Holding locals. Node prints the same; the
   poison check build (a freed block never handed out again, a share or a
   drop of one stopping the run) prints it too. *)
let counted_strings =
  "function label(i: i64): string {\n\
          return \"L\" + i;\n\
        }\n\
        let last: string = \"\";\n\
        function keep(s: string): void {\n\
          last = s;\n\
        }\n\
        function shortened(i: i64): i64 {\n\
          let t: string = label(i);\n\
          t += \"x\";\n\
          if (i % 2 === 0) return t.length;\n\
          t = t + \"y\";\n\
          return t.length;\n\
        }\n\
        const names: string[] = [\"a\", \"b\", \"c\", \"d\"];\n\
        let total: i64 = 0;\n\
        for (let i: i64 = 0; i < 100000; i++) {\n\
          let s: string = label(i);\n\
          total += (s + \"!\").length + (\"n\" + i).length + `${i}-${i}`.length;\n\
          names[i % 4] = label(i);\n\
          keep(label(i + 1));\n\
          total += shortened(i);\n\
          const w: string = i % 2 === 0 ? label(i) : \"odd\";\n\
          total += w.length + String(toNumber(i) * 0.5).length + label(i).slice(1, 3).length + names.join(\",\").length;\n\
          switch (label(i % 3)) {\n\
            case \"L0\":\n\
              total += 1;\n\
              break;\n\
            default:\n\
              total += 2;\n\
          }\n\
          if (i % 7 === 0) continue;\n\
          let u: string = label(i);\n\
          for (let k: i64 = 0; k < 2; k++) {\n\
            let v: string = u + k;\n\
            if (k === 1) break;\n\
            total += v.length;\n\
          }\n\
        }\n\
        console.log(total, last, names.join(\",\"));"

let () =
  let expected = "7729338 L100000 L99996,L99997,L99998,L99999\n[exit 0]" in
  check "the counts free every string: 100,000 passes in a 1 MB heap" (ran ~heap_cap:1_000_000L counted_strings) expected;
  check "the counts under the poison check build" (ran ~poison:true counted_strings) expected

(* The step 10 review's findings: an assignment used as a value is
   refused (the memory facts read none, and wasm refuses it), its near
   miss an assignment of its own; and a for's init a scope of its own, so
   a Holding name it declares is dropped where the loop ends, never on a
   path that skipped the loop. *)
let () =
  check "refused: a string assignment used as a value"
    (refused_with "function f(): void {\n  let s: string = \"a\" + String(1);\n  console.log(s, s = \"q\");\n}\nf();" "a string assignment used as a value")
    "not compiled yet: a string assignment used as a value;";
  check "near miss: the assignment its own statement"
    (ran ~poison:true "function f(): void {\n  let s: string = \"a\" + String(1);\n  console.log(s);\n  s = \"q\";\n  console.log(s);\n}\nf();")
    "a1\nq\n[exit 0]";
  check "a for's init in its own scope, under a brace-less if"
    (ran ~poison:true "function f(n: i64): void {\n  if (n > 0) for (let s: string = \"a\"; s.length < 3; s += \"b\") console.log(s);\n}\nf(1);\nf(0);\nf(2);")
    "a\nab\na\nab\n[exit 0]";
  check "a for's init in its own scope: a brace-less for in a loop, 100,000 trips in a 1 MB heap"
    (ran ~heap_cap:1_000_000L
       "function g(): i64 {\n  let n: i64 = 0;\n  for (let k: i64 = 0; k < 100000; k++) for (let s: string = \"a\" + String(k); s.length < 8; s += \"b\") n += 1;\n  return n;\n}\nconsole.log(g());")
    "211110\n[exit 0]"

let () =
  check "every boolean producer, through === with true and false"
    (ran
       "let x: i64 = 3;\nlet y: i64 = 4;\nlet c: boolean = x < y;\nlet k: boolean = true;\nlet n: boolean = !c;\nlet a: boolean = c && k;\n\
        let o: boolean = n || c;\nlet m: boolean = c;\nm = n;\nlet s: boolean = x > 0 ? c : n;\nlet e: boolean = c === n;\n\
        let f: boolean = x !== y;\n\
        console.log(c === true, c === false, k === true, k === false, n === true, n === false);\n\
        console.log(a === true, a === false, o === true, o === false, m === true, m === false);\n\
        console.log(s === true, s === false, e === true, e === false, f === true, f === false);\n\
        console.log(c, k, n, a, o, m, s, e, f);")
    "true false true false false true\ntrue false true false false true\ntrue false false true true false\ntrue true false true true false true false true\n[exit 0]";
  check "INT32_MIN % -1 is 0, and a remainder takes its dividend's sign"
    (ran "let a: i32 = -2147483648;\nlet b: i32 = -1;\nlet p: i64 = -7;\nlet q: i64 = 2;\nlet r: i64 = 7;\nconsole.log(a % b, p % q, r % -q, p % -q);")
    "0 -1 1 -1\n[exit 0]";
  check "a remainder by 0 traps with its message"
    (ran "let a: i64 = 5;\nlet b: i64 = 0;\nconsole.log(\"before\");\nconsole.log(a % b);")
    "before\nkava: i64 remainder by zero: `%` (plant.kava, line 4, column 15)\n[exit 1]";
  check "the bitwise operators on 32-bit words, a shift count's low 5 bits"
    (ran "let p: i32 = -8;\nlet k: i32 = 33;\nconsole.log(p >> 1, p >>> 28, p << 2, ~p, p & 5, p | 1, p ^ 3, p << k, p >>> 0);")
    "-4 15 -32 7 0 -7 -5 -16 4294967288\n[exit 0]";
  check "evaluation order: an operand read before the right side writes it"
    (ran "let x: i64 = 1;\nconsole.log(x + (x = 5), x);\nlet i: i64 = 0;\nconsole.log(i++, i++, i, --i);")
    "6 5\n0 1 2 1\n[exit 0]";
  check "a compound whose right side steps its own target: the target read first, the step's value after"
    (ran "let x: i64 = 5;\nx -= ++x;\nlet y: i64 = 5;\ny += ++y;\nlet z: i32 = 12;\nz &= ++z;\nlet w: i64 = 3;\nw *= ++w;\nconsole.log(x, y, z, w);")
    "-1 11 12 12\n[exit 0]";
  check "for (;;) {}, a cycle of empty blocks: compiles (it runs forever)"
    (match X86_lowering.Program_executable.compiled ~file:"plant.kava" "let i: i64 = 0;\nconsole.log(i);\nfor (;;) {}" with
     | Compiled _ -> "compiled"
     | Kava_refused why -> "kava refused: " ^ why
     | Lowering_refused r -> X86_lowering.Program_executable.refusal_text r
     | exception Failure why -> why)
    "compiled";
  check "near miss: while (true) {}, its header a constant's branch: compiles"
    (match X86_lowering.Program_executable.compiled ~file:"plant.kava" "let i: i64 = 0;\nconsole.log(i);\nwhile (true) {}" with
     | Compiled _ -> "compiled"
     | Kava_refused why -> "kava refused: " ^ why
     | Lowering_refused r -> X86_lowering.Program_executable.refusal_text r
     | exception Failure why -> why)
    "compiled";
  (* A break keeps no place: the refusal names the last one met before it,
     here its if's test, the === at line 3, column 13. *)
  (* A form the memory facts don't read is their refusal (Facts_refusal),
     reported as x86's, by name: a labelled block. *)
  check "the facts' refusal, by name: a labelled break out of a block"
    (ran "let i: i64 = 0;\nblock: {\n  if (i === 0) break block;\n  console.log(i);\n}")
    ("not compiled yet: a label on a statement that is not a loop; " ^ X86_lowering.Program_executable.supported);
  check "near miss: a labelled break out of a loop"
    (ran "let i: i64 = 0;\nblock: while (true) {\n  if (i === 0) break block;\n}\nconsole.log(i);") "0\n[exit 0]";
  check "refused: a conditional of untyped literals (no known kind)"
    (refused_with "let i: i64 = 3;\nconsole.log(i > 2 ? 10 : 20);" "a conditional of no known kind") "not compiled yet: a conditional of no known kind;";
  check "near miss: an integer's conditional" (ran "let i: i64 = 3;\nlet j: i64 = i > 2 ? 10 : 20;\nconsole.log(j);") "10\n[exit 0]";
  check "fourteen values live around a loop: some spilled, every one right"
    (ran
       "let a1: i64 = 1; let a2: i64 = 2; let a3: i64 = 3; let a4: i64 = 4; let a5: i64 = 5; let a6: i64 = 6; let a7: i64 = 7;\n\
        let a8: i64 = 8; let a9: i64 = 9; let a10: i64 = 10; let a11: i64 = 11; let a12: i64 = 12; let a13: i64 = 13; let a14: i64 = 14;\n\
        for (let i: i64 = 0; i < 3; i++) { a1 += i; a2 += a1; a3 += a2; a4 += a3; a5 += a4; a6 += a5; a7 += a6; a8 += a7; a9 += a8; a10 += a9; a11 += a10; a12 += a11; a13 += a12; a14 += a13; }\n\
        console.log(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14);")
    "4 9 20 41 77 134 219 340 506 727 1014 1379 1835 2396\n[exit 0]";
  check "a switch: the first case that holds, fall-through, the default written in the middle"
    (ran
       "for (let i: i64 = 0; i < 4; i++) {\n  switch (i) {\n    case 1: console.log(\"one\");\n    default: console.log(\"other\");\n    case 2: console.log(\"two\"); break;\n    case 3: console.log(\"three\");\n  }\n}")
    "other\ntwo\none\nother\ntwo\ntwo\nthree\n[exit 0]";
  check "while, do, break and continue, nested, a labelled break"
    (ran
       "let n: i64 = 0;\nouter: for (let i: i64 = 0; i < 5; i++) {\n  let j: i64 = 0;\n  while (true) {\n    j++;\n    if (j > i) break;\n    if (j === 3) break outer;\n    if (j % 2 === 0) continue;\n    n += j;\n  }\n}\nlet d: i64 = 0;\ndo { d++; } while (d < 4);\nconsole.log(n, d);")
    "3 4\n[exit 0]";
  check "an i64 product past 2^53 traps (the machine's overflow or the range)"
    (ran "let a: i64 = 4294967296;\nlet b: i64 = 4294967296;\nconsole.log(a * 2);\nconsole.log(a * b);")
    "8589934592\nkava: i64 overflow: `*` (plant.kava, line 4, column 15)\n[exit 1]";
  check "a function with a string parameter prints it" (ran "function f(s: string): void { console.log(s); }\nf(\"a\");") "a\n[exit 0]";
  check "refused: a function with a number parameter"
    (refused_with "function f(x: Map<string, i64>): void { console.log(x.size); }\nf(new Map());" "a parameter of a kind other than an integer, a boolean, a string, a number or an array of them (X3)")
    "not compiled yet: a parameter of a kind other than an integer, a boolean, a string, a number or an array of them (X3);";
  check "near miss: a function with an integer parameter" (ran "function f(i: i64): void { console.log(i); }\nf(3);") "3\n[exit 0]";
  (* Typing lets a rest parameter and an unsigned function past (the x23
     review's F2, F3): each a refusal by name, never a kava bug, beside its
     near miss. An extra argument is typing's refusal (F1), x86's own
     refusal of it a backstop behind it (its plant: 79ae7a7f). *)
  let extra = "a call with other than one argument for each parameter" in
  let typing_extra at = "kava refused: type: `f` takes 1 parameter, and this call passes 2 arguments: pass exactly one for each parameter (JavaScript would drop the rest) (" ^ at ^ ")" in
  check "refused: an extra argument to a copied (inlined) function"
    (refused_with "let one: i64 = 1;\nfunction f(a: i64): i64 { return a; }\nconsole.log(f(one, one));" extra) (typing_extra "line 3, column 20");
  check "refused: an extra argument to a called (recursive) function"
    (refused_with "let one: i64 = 1;\nfunction f(a: i64): i64 { if (a > 5) return a; return f(a + 1, one); }\nconsole.log(f(one));" extra)
    (typing_extra "line 2, column 64");
  check "near miss: one argument each" (ran "let one: i64 = 1;\nfunction f(a: i64): i64 { if (a > 5) return a; return f(a + 1); }\nconsole.log(f(one));") "6\n[exit 0]";
  check "refused: a rest parameter"
    (refused_with "function f(...xs: i64[]): i64 { return 0; }\nconsole.log(1);" "a function's rest parameter (X3)") "not compiled yet: a function's rest parameter (X3);";
  check "near miss: an i64 parameter" (ran "function f(x: i64): i64 { return 0; }\nlet k: i64 = 1;\nconsole.log(k);") "1\n[exit 0]";
  check "refused: a function with no signature"
    (refused_with "function f(a) { return a; }\nconsole.log(1);" "a function with no signature (no type written on its parameters or result)")
    "not compiled yet: a function with no signature (no type written on its parameters or result);";
  check "near miss: its signature written" (ran "function f(a: i64): i64 { return a; }\nlet k: i64 = 1;\nconsole.log(k);") "1\n[exit 0]";
  check "recursion: fib(20), n and fib(n - 1) live across calls"
    (ran "function fib(n: i64): i64 {\n  if (n < 2) return n;\n  return fib(n - 1) + fib(n - 2);\n}\nconsole.log(fib(20));")
    "6765\n[exit 0]";
  check "nine arguments: six in registers, three on the stack, a boolean among them"
    (ran
       "function pick(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64, flag: boolean): i64 {\n\
        \  return flag ? a - b + c - d + e - f + g - h : h;\n}\nconsole.log(pick(1, 2, 3, 4, 5, 6, 7, 8, true), pick(1, 2, 3, 4, 5, 6, 7, 8, false));")
    "-4 8\n[exit 0]";
  check "five values live across calls in a loop, at the top level: three callee-saved, two split at each call"
    (ran
       "function id(x: i64): i64 { return x; }\nlet a: i64 = 1; let b: i64 = 2; let c: i64 = 3; let d: i64 = 4; let e: i64 = 5;\n\
        for (let i: i64 = 0; i < 3; i++) { a = a + id(b); b = b + id(c); c = c + id(d); d = d + id(e); e = e + id(i); }\n\
        console.log(a, b, c, d, e);")
    "20 28 30 20 8\n[exit 0]";
  check "the same in a function: its prologue saves the callee-saved registers it uses, the caller's survive"
    (ran
       "function id(x: i64): i64 { return x; }\n\
        function mixed(k: i64): i64 {\n  let a: i64 = 1; let b: i64 = 2; let c: i64 = 3; let d: i64 = 4; let e: i64 = 5;\n\
        \  for (let i: i64 = 0; i < k; i++) { a = a + id(b); b = b + id(c); c = c + id(d); d = d + id(e); e = e + id(i); }\n\
        \  return a * 10000 + b * 1000 + c * 100 + d * 10 + e;\n}\n\
        let p: i64 = 7; let q: i64 = 8; let r: i64 = 9; let s: i64 = 10;\nlet m: i64 = mixed(3);\nconsole.log(m, p, q, r, s, p + q + r + s);")
    "231208 7 8 9 10 34\n[exit 0]";
  check "a top-level binding a function writes and reads lives in .bss; a boolean result"
    (ran
       "let count: i64 = 0;\nfunction bump(by: i64): void { count += by; }\nfunction isEven(n: i64): boolean { return n % 2 === 0; }\n\
        bump(3);\nbump(4);\nconsole.log(count, isEven(count), isEven(4));")
    "7 false true\n[exit 0]";
  check "mutual recursion, an early return from a void"
    (ran
       "function isOdd(n: i64): boolean { if (n === 0) return false; return isEven(n - 1); }\n\
        function isEven(n: i64): boolean { if (n === 0) return true; return isOdd(n - 1); }\n\
        function show(n: i64): void { if (n < 0) return; console.log(n, isEven(n)); }\nshow(-1);\nshow(7);\nshow(10);")
    "7 false\n10 true\n[exit 0]";
  check "a trap in a function: its message and place, stdout before it"
    (ran "function square(x: i64): i64 {\n  return x * x;\n}\nconsole.log(square(3));\nconsole.log(square(4294967296));")
    "9\nkava: i64 overflow: `*` (plant.kava, line 2, column 12)\n[exit 1]";
  check "a number's text (X3 step 8): console.log's -0, String's and a piece's 0"
    (ran "let z: number = 1.5;\nconst m: number = -0;\nconsole.log(z, -z, 0.1 + 0.2, z * 1e21, m, String(m) + \"|\", \"n\" + m, 1 / m, z / 0 - z / 0);")
    "1.5 -1.5 0.30000000000000004 1.5e+21 -0 0| n0 -Infinity NaN\n[exit 0]";
  check "near miss: an integer binding" (ran "let z: i64 = 1;\nconsole.log(z);") "1\n[exit 0]";
  check "divTrunc and divFloor: the quotient cut toward 0, or floored by a remainder of the divisor's other sign"
    (ran
       "let p: i64 = -7;\nlet q: i64 = 2;\nlet r: i64 = 7;\nlet s: i64 = -8;\n\
        console.log(divTrunc(p, q), divTrunc(r, -q), divFloor(p, q), divFloor(r, -q), divFloor(s, q), divFloor(r, q), divFloor(0, -q));")
    "-3 -3 -4 -4 -4 3 0\n[exit 0]";
  check "an i32's -2^31 / -1 traps with the quotient's overflow (no fault)"
    (ran "let a: i32 = -2147483648;\nlet b: i32 = -1;\nconsole.log(divTrunc(a, 2));\nconsole.log(divFloor(a, b));")
    "-1073741824\nkava: i32 overflow: `divFloor` (plant.kava, line 4, column 13)\n[exit 1]";
  check "a divisor of 0 traps with the division's message"
    (ran "let a: i64 = 7;\nlet b: i64 = 0;\nconsole.log(divTrunc(a, b));")
    "kava: i64 division by zero: `divTrunc` (plant.kava, line 3, column 13)\n[exit 1]";
  check "Math's integer methods: min, max, abs, the roundings, imul"
    (ran "let a: i64 = -5;\nlet b: i32 = 65537;\nconsole.log(Math.min(3, a), Math.max(Math.max(3, a), 9), Math.abs(a), Math.abs(-a), Math.floor(a), Math.imul(b, b), Math.imul(b, 3));")
    "-5 9 5 5 -5 131073 196611\n[exit 0]";
  check "Math.abs of an i32's -2^31 traps (it leaves i32)"
    (ran "let a: i32 = -2147483648;\nconsole.log(Math.abs(a));") "kava: i32 overflow: `Math.abs` (plant.kava, line 2, column 13)\n[exit 1]";
  check "wrapI32 of an integer: its low word, sign-extended"
    (ran "let a: i64 = 4294967297;\nlet b: i64 = 2147483648;\nconsole.log(wrapI32(a), wrapI32(b));") "1 -2147483648\n[exit 0]";
  check "refused: wrapI32 of a number (f64)" (refused_with "let z: number = 1.5;\nconsole.log(wrapI32(z));" "wrapI32 of a number (f64) (X3)")
    "not compiled yet: wrapI32 of a number (f64) (X3);";
  check "refused before any kind is asked: a global builtin x86 doesn't compile (typing proves no shape for its call)"
    (String.concat "|" [ refused_with "let a: i64 = 7;\nconsole.log(isNaN(toNumber(a)));" "a call of isNaN"; refused_with "let a: i64 = 7;\nconsole.log(Number.isFinite(toNumber(a)));" "Number.isFinite" ])
    "not compiled yet: a call of isNaN;|not compiled yet: Number.isFinite;";
  check "near miss: String of an integer, a number and a boolean" (ran "let a: i64 = 7;\nconst z: number = -0;\nconsole.log(String(a) + String(z) + String(a > 1));") "70true\n[exit 0]";
  check "near miss: divTrunc" (ran "let a: i64 = 7;\nconsole.log(divTrunc(a, 2));") "3\n[exit 0]";
  check "a Math method x86 doesn't compile is refused by name, before any kind is asked"
    (refused_with "let a: i64 = 7;\nconsole.log(Math.sign(a));" "Math.sign") "not compiled yet: Math.sign;";
  check "toI32 of an i64 narrows it, checked; past i32 its value printed"
    (ran "let a: i64 = 7;\nlet b: i64 = 3000000000;\nconsole.log(toI32(a));\nconsole.log(toI32(b));")
    "7\nkava: toI32 of 3000000000 traps: no i32 holds it (plant.kava, line 4, column 13)\n[exit 1]";
  check "a string binding prints" (ran "let s: string = \"a\";\nconsole.log(s);") "a\n[exit 0]";
  check "near miss: a string literal printed" (ran "let one: i64 = 1;\nconsole.log(\"a\", one, true);") "a 1 true\n[exit 0]";
  check "a function's string result prints" (ran "function s(): string { return \"a\"; }\nconsole.log(s());") "a\n[exit 0]";
  check "refused: a function's result of a kind other than an integer, a boolean, a string or a number"
    (refused_with "function s(): Map<string, i64> { return new Map(); }\nconsole.log(s().size);" "a function's result of a kind other than an integer, a boolean, a string, a number or an array of them (X3)")
    "not compiled yet: a function's result of a kind other than an integer, a boolean, a string, a number or an array of them (X3);";
  check "near miss: an integer result" (ran "function s(): i64 { return 1; }\nconsole.log(\"x\", s());") "x 1\n[exit 0]";
  check "console.log of a void call's value: typing refuses it (Typing_texts.void_value_refusal)"
    (ran "function a(): void { }\nconsole.log(a());")
    "kava refused: type: `a`'s result is `void`, so its call gives no value to use here: call it as a statement of its own, or give `a` its result's type (line 2, column 13)";
  check "near miss: the void call as a statement of its own" (ran "function a(): void { console.log(\"a\"); }\na();") "a\n[exit 0]";
  check "a trap 50 frames deep: its message and place, the frames never unwound"
    (ran "function down(n: i64, x: i64): i64 {\n  if (n === 0) return x * x;\n  return down(n - 1, x) + 1;\n}\nconsole.log(down(3, 3));\nconsole.log(down(50, 4294967296));")
    "12\nkava: i64 overflow: `*` (plant.kava, line 2, column 25)\n[exit 1]";
  check "calls inside a call's arguments, one among its stack arguments"
    (ran
       "function g(x: i64): i64 { return x * 3; }\nfunction h(y: i64): i64 { return y - 7; }\nfunction f(a: i64, b: i64): i64 { return a * 1000 + b; }\n\
        function k(a: i64, b: i64, c: i64, d: i64, e: i64, ff: i64, gg: i64): i64 { return a + 2 * b + 3 * c + 4 * d + 5 * e + 6 * ff + 7 * gg; }\n\
        console.log(k(g(1), h(2), g(3), h(4), g(5), h(6), f(g(7), h(8))));")
    "147084\n[exit 0]";
  check "a global's compound whose right side calls a writer of it: the target read first"
    (ran
       "let g: i64 = 1;\nfunction inc(): i64 { g = g + 10; return g; }\ng += inc();\nconsole.log(g);\ng = g * inc();\nconsole.log(g);\ng -= inc() - g;\nconsole.log(g);\n\
        function three(a: i64, b: i64, c: i64): i64 { return a * 1000000 + b * 1000 + c; }\ng = 1;\nconsole.log(three(g++, ++g, g), g);\n\
        function inner(): i64 { g += inc(); return g; }\ng = 2;\nconsole.log(inner(), g);")
    "12\n264\n264\n1003003 3\n14 14\n[exit 0]";
  check "inlined copies (Inlining's plan): a copy in another copy's arguments binds its parameters only after every argument"
    (ran "function f(a: i64, b: i64): i64 { return a * 1000 + b; }\nconsole.log(f(f(f(1, 2), f(3, 4)), f(f(5, 6), f(7, 8))));") "1010017008\n[exit 0]";
  check "a trap in an inlined copy: its function's message and place"
    (ran "function step(x: i64): i64 {\n  return x * 3;\n}\nlet v: i64 = 1;\nfor (let i: i64 = 0; i < 40; i++) { v = step(v); }\nconsole.log(v);")
    "kava: i64 overflow: `*` (plant.kava, line 2, column 12)\n[exit 1]";
  check "near miss: the loop short of the range" (ran "function step(x: i64): i64 {\n  return x * 3;\n}\nlet v: i64 = 1;\nfor (let i: i64 = 0; i < 30; i++) { v = step(v); }\nconsole.log(v);") "205891132094649\n[exit 0]";
  check "a boolean top-level constant, read as its literal (and so a Constant argument of a copy)"
    (ran "const on: boolean = true;\nfunction pick(b: boolean, x: i64): i64 { return b ? x : 0; }\nconsole.log(on, pick(on, 5), pick(false, 5));") "true 5 0\n[exit 0]";
  (* A stack overflow (deep recursion stays a plain segfault in X2) loses
     no text printed before it: Runtime.guard's handler flushes, then the
     program dies by SIGSEGV (the x24 review's F-pre). *)
  (let got = ran "function down(n: i64): i64 {\n  if (n === 0) return 0;\n  return down(n - 1) + 1;\n}\nconsole.log(\"start\");\nconsole.log(down(100000));\nconsole.log(down(100000000));\nconsole.log(\"never\");" in
   (* The shell that runs it says 128 + 11, after its own words on the
      signal, which differ by the box's core settings. *)
   check "a stack overflow: the text printed before it, then death by SIGSEGV"
     (if String.starts_with ~prefix:"start\n100000\n" got && String.ends_with ~suffix:"[exit 139]" got && not (String.ends_with ~suffix:"never\n[exit 139]" got) then "the text, then SIGSEGV" else got)
     "the text, then SIGSEGV");
  check "near miss: the same recursion shallow enough" (ran "function down(n: i64): i64 {\n  if (n === 0) return 0;\n  return down(n - 1) + 1;\n}\nconsole.log(\"start\");\nconsole.log(down(100000));") "start\n100000\n[exit 0]";
  check "a function named _start compiles: the entry's symbol holds a `.` (Elf.entry), so no kava name meets it"
    (ran "function _start(n: i64): i64 { return n + 1; }\nconsole.log(_start(41));") "42\n[exit 0]";
  (* Global_uses.is_named, the fact's one home both backends ask (x22
     review D1): a top-level binding a
     function reads, assigns or steps, beside one only the entry names. *)
  let named_by_a_function text =
    match Middle.Kava_program.read ~file:"plant.kava" text with
    | Error (refusal : Middle.Refusal.t) -> "kava refused: " ^ refusal.why
    | Ok read ->
        let facts = Lowering_facts.Program_facts.of_read ~exports:[] ~keep:[] read in
        let names = ref [] in
        List.iter
          (function
            | Ast.Declare (_, declarators) ->
                List.iter
                  (fun (d : Ast.declarator) ->
                    match d.pattern with
                    | Leaf (To_name (name, Local { binding; _ }, _)) when Middle.Global_uses.is_named facts.global_uses binding -> names := name :: !names
                    | _ -> ())
                  declarators
            | _ -> ())
          read.compilers_tree.statements;
        String.concat " " (List.sort compare !names)
  in
  check "the top-level bindings a function reads, assigns or steps"
    (named_by_a_function "let r: i64 = 1;\nlet w: i64 = 2;\nlet s: i64 = 3;\nlet own: i64 = 4;\nfunction f(): void { console.log(r); w = 5; s++; }\nf();\nown = r + w + s;\nconsole.log(own);")
    "r s w";
  check "near miss: no function names one" (named_by_a_function "let own: i64 = 4;\nfunction f(): void { console.log(1); }\nf();\nown++;\nconsole.log(own);") "";
  (* Typing_facts.result, typing's one answer both backends read (x24
     review F4): Value of a written type, Void (`: void` written, or no
     result type and no `return` giving a value), Untyped (no result type,
     a value). Each function's, in written order. *)
  let results text =
    match Middle.Kava_program.read ~file:"plant.kava" text with
    | Error (refusal : Middle.Refusal.t) -> "kava refused: " ^ refusal.why
    | Ok read ->
        let facts = Lowering_facts.Program_facts.of_read ~exports:[] ~keep:[] read in
        String.concat " "
          (List.map
             (fun (f : Lowering_facts.Program_facts.top_function) ->
               f.definition.name ^ "="
               ^ match f.signature with
                 | Some { result = Value shape; _ } -> Middle.Kava_types.spelling shape
                 | Some { result = Void; _ } -> "Void"
                 | Some { result = Untyped; _ } -> "Untyped"
                 | None -> "none")
             facts.function_order)
  in
  check "each function's result: a written type, void written or found, untyped"
    (results "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction a(): void { n += 1; }\nfunction w() { return u(); }\nfunction k() { return n; }\nfunction t(): i64 { return n; }\nu();\na();\nw();\nk();\nconsole.log(t());")
    "u=Void a=Void w=Void k=Untyped t=i64";
  check "an untyped function's value printed: refused by its own rule, not as a void's"
    (refused_with "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction k() { return n; }\nconsole.log(k());" "console.log of a value of a function with no result type")
    "not compiled yet: console.log of a value of a function with no result type;";
  check "near miss: the untyped call as a statement of its own, its value dropped" (ran "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction k() { n += 2; return n; }\nk();\nconsole.log(n);") "2\n[exit 0]";
  check "a function found void passes on a void call (`return u()`), called as a statement"
    (ran "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction w1() { return u(); }\nfunction w2() { return w1(); }\nw2();\nw2();\nconsole.log(n);") "2\n[exit 0]";
  check "near miss: a typed function's value printed" (ran "let n: i64 = 0;\nfunction u() { n += 1; }\nfunction t(): i64 { u(); return n; }\nconsole.log(t(), t());") "1 2\n[exit 0]";
  Printf.printf "X86 LOWERING: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
