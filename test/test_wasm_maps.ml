open Harness

open Wasm_lowering

let outcome text =
  match Program_module.compiled ~file:"pin.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what
  | exception Failure why -> "crashed: " ^ why

let refused text what = same text (outcome text) what
let compiled text = same text (outcome text) "compiled"

let () =
  let walks loop = "type Walks = { distance: Map<string, i64>, ds: i64[] };\nfunction g(w: Walks): i64 {\n  let t: i64 = 0;\n  " ^ loop ^ "\n  return t;\n}\nprint_line(`${1}`);" in
  compiled (walks "for (const d of w.distance.values()) t += d;");
  compiled (walks "for (const d of w.ds) t += d;");
  compiled (walks "for (const [k, d] of w.distance) t += d + k.length;");
  compiled (walks "for (const k of w.distance.keys()) t += k.length;");
  let in_function body = "function f(m: Map<string, i64>): i64 {\n" ^ body ^ "\n}\nprint_line(`${1}`);" in
  refused (in_function "  const s: Set<string> = new Set(m.keys());\n  return s.size;") "a Map or a Set made from items (`new Set(xs)`)";
  compiled (in_function "  const s: Set<string> = new Set();\n  for (const k of m.keys()) s.add(k);\n  return s.size;");
  refused (in_function "  return m.take(\"a\");") "the Map or Set method `take` (the lowering writes a Map's get, set, has and delete, a Set's add, has and delete, the size property, and the walks: a Map, its keys(), values() and entries(), and a Set, in a for-of's head)";
  let in_set body = "function f(s: Set<string>): i64 {\n  let n: i64 = 0;\n  " ^ body ^ "\n  return n;\n}\nprint_line(`${1}`);" in
  refused (in_set "for (const x of s.values()) n += x.length;")
    "kava refused: type: `s.values()`: `values` on a Set<string>, with these arguments, isn't among the methods the type rules know: use `add`, `has` or `delete`, or walk it with `for...of` (line 3, column 27)";
  compiled (in_set "for (const x of s) n += x.length;");
  compiled (in_function "  return m.get(\"a\");");
  refused "const m: Map<string, i64> = new Map();\nfunction g(): void {\n  print_line(`${m}`);\n}\ng();" "kava refused: type: `m` is a template's slot, which converts it to text, but it is Map<string, i64>, not a number, a boolean or a string: write the field or the text you mean (line 3, column 17)";
  compiled "const m: Map<string, i64> = new Map();\nprint_line(`${m.size}`);";
  compiled "const m: Map<i64, string> = new Map();\nm.set(-1, \"a\");\nconst s: Set<i32> = new Set();\ns.add(3);\nprint_line(`${m.get(-1)} ${s.has(3)}`);";

  finish "WASM MAPS"
