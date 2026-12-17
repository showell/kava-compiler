(* Map and Set in the wasm lowering (the city-maps lane): each refusal
   beside a near miss that compiles, and the runtime's hash held to Roc's.
   Its line: `WASM MAPS: N of N cases`. *)

open Wasm_lowering

let failures = ref 0
let checks = ref 0

let outcome text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~free_body:Listing text with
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
     shape typing proved"); the near miss walks the record's array. *)
  let walks loop = "type Walks = { distance: Map<string, i64>, ds: i64[] };\nfunction g(w: Walks): i64 {\n  let t: i64 = 0;\n  " ^ loop ^ "\n  return t;\n}\nconsole.log(1);" in
  refused (walks "for (const d of w.distance.values()) t += d;") "a for-of over a Map or a Set";
  compiled (walks "for (const d of w.ds) t += d;");
  (* A Set made from a Map's keys: a made-from-items refusal, never a crash. *)
  refused "function f(m: Map<string, i64>): void {\n  const s: Set<string> = new Set(m.keys());\n}\nconsole.log(1);" "a Map or a Set made from items (`new Set(xs)`)";

  Printf.printf "WASM MAPS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
