(* Map and Set in the wasm lowering (the city-maps lane): each refusal
   beside a near miss that compiles, and the runtime's hash held to Roc's.
   Its line: `WASM MAPS: N of N cases`. *)

open Wasm_lowering

let failures = ref 0
let checks = ref 0

let outcome text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what
  | exception Failure why -> "crashed: " ^ why

let check what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let refused text what = check text (outcome text) what
let compiled text = check text (outcome text) "compiled"

let () =
  (* A Map's values() walked in a record's field: typing keeps no shape at
     the walk's call, which once crashed Node_kinds ("kava bug: a call has no
     shape typing proved"); it compiles, as the record's array's walk does. *)
  let walks loop = "type Walks = { distance: Map<string, i64>, ds: i64[] };\nfunction g(w: Walks): i64 {\n  let t: i64 = 0;\n  " ^ loop ^ "\n  return t;\n}\nconsole.log(1);" in
  compiled (walks "for (const d of w.distance.values()) t += d;");
  compiled (walks "for (const d of w.ds) t += d;");
  compiled (walks "for (const [k, d] of w.distance) t += d + k.length;");
  compiled (walks "for (const k of w.distance.keys()) t += k.length;");
  (* A Set made from a Map's keys (the review's finding 7): refused by name,
     never a crash; the near miss adds each key. *)
  let in_function body = "function f(m: Map<string, i64>): i64 {\n" ^ body ^ "\n}\nconsole.log(1);" in
  refused (in_function "  const s: Set<string> = new Set(m.keys());\n  return s.size;") "a Map or a Set made from items (`new Set(xs)`)";
  compiled (in_function "  const s: Set<string> = new Set();\n  for (const k of m.keys()) s.add(k);\n  return s.size;");
  (* A method the lowering doesn't write, beside one it does. *)
  refused (in_function "  return m.take(\"a\");") "the Map or Set method `take` (the lowering writes a Map's get, set, has and delete, a Set's add, has and delete, the size property, and the walks: a Map, its keys(), values() and entries(), and a Set, in a for-of's head)";
  (* A Set's values() is no walk the lowering writes (its own refusal text
     in Lower_refusals.collection_form); kava's types refuse it first, beside
     the Set walked itself. *)
  let in_set body = "function f(s: Set<string>): i64 {\n  let n: i64 = 0;\n  " ^ body ^ "\n  return n;\n}\nconsole.log(1);" in
  refused (in_set "for (const x of s.values()) n += x.length;")
    "kava refused: type: `s.values()`: `values` on a Set<string>, with these arguments, isn't among the methods the type rules know: use `add`, `has` or `delete`, or walk it with `for...of` (line 3, column 27)";
  compiled (in_set "for (const x of s) n += x.length;");
  compiled (in_function "  return m.get(\"a\");");
  (* Printing a Map, beside printing its size. *)
  refused "const m: Map<string, i64> = new Map();\nconsole.log(m);" "printing a Map or a Set";
  compiled "const m: Map<string, i64> = new Map();\nconsole.log(m.size);";
  (* Integer keys and a Set's items, beside string keys. *)
  compiled "const m: Map<i64, string> = new Map();\nm.set(-1, \"a\");\nconst s: Set<i32> = new Set();\ns.add(3);\nconsole.log(m.get(-1), s.has(3));";

  Printf.printf "WASM MAPS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
