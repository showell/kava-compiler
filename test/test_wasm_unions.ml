(* Tagged unions on wasm (wasm/lowering/value_kind.ml's union records,
   Node_kinds' tag reads, Lower's compared_side, Lower_refusals): each rule
   beside its near miss. A union lives as its union record of scalars does,
   a value record's slots (Value_records), so it holds no heap: no union
   literal is an Escapes site. The runs themselves are oracles/wasm/extra's
   unions-*.kava, held to node over the strip. Its line:
   `WASM UNIONS: N of N cases`. *)

open Wasm_lowering
open Middle
open Lowering_facts

let failures = ref 0
let checks = ref 0

let check_text what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

let outcome text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

let analysed text =
  match Program_module.analysed ~file:"plant.kava" ~exports:[] ~keep:[] text with
  | Ok r -> r
  | Error why -> failwith ("a plant stopped: " ^ why)

let fit = "type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };\n"
let piece = "type Piece = { tag: \"Word\", start: i64, len: i64, width: number, last: boolean } | { tag: \"Break\", start: i64 };\n"

let () =
  (* The union record: `tag`, then each payload name once, in tag order. *)
  let piece_union : Kava_types.union =
    { name = "Piece";
      variants =
        [ { tag = "Word"; payload = [ ("start", Whole I64); ("len", Whole I64); ("width", Number); ("last", Boolean) ] };
          { tag = "Break"; payload = [ ("start", Whole I64) ] } ] }
  in
  check_text "a union record's fields: the tag, then each name once in tag order"
    (String.concat ", " (List.map fst (Union_facts.record_fields piece_union))) "tag, start, len, width, last";
  check_text "tags numbered in byte order" (Printf.sprintf "%d %d" (Union_facts.tag_number piece_union "Break") (Union_facts.tag_number piece_union "Word")) "0 1";
  check_text "the record leads back to its union"
    (match Union_facts.record_union (Union_facts.record_fields piece_union) with Some u -> u.name | None -> "none") "Piece";
  check_text "near miss: a plain record of the same fields is no union"
    (match Union_facts.record_union [ ("tag", Whole I64); ("start", Whole I64) ] with Some u -> u.name | None -> "none") "none";
  (* Which comparisons of a tag a lowering compiles: === and !== alone. *)
  let tag_union (e : Ast.expression) = match e with Name ("k", _, _) -> Some piece_union | _ -> None in
  let tag_written operator written =
    match Union_facts.compared_tag ~operator ~tag_union (Name ("k", Global 0, { line = 1; column = 1; offset = 0; origin = Written })) (Text written) with
    | Some (u, t) -> Printf.sprintf "%s %s %d" u.name t (Union_facts.tag_number u t)
    | None -> "none"
  in
  let tag_of operator = tag_written operator "Word" in
  check_text "=== of a tag and a written tag compares their numbers" (tag_of Strict_equal) "Piece Word 1";
  check_text "near miss: < of a tag is no tag comparison" (tag_of Less) "none";
  check_text "near miss: a written tag no variant has is no tag comparison (tag_number is never asked of it)" (tag_written Strict_equal "Wurd") "none";
  (* Which tag reads a lowering compiles (compared_tag_receiver): one side
     of a tag comparison, read by its receiver; any other is refused. *)
  let at : Lexer.source_position = { line = 1; column = 1; offset = 0; origin = Written } in
  let k : Ast.expression = Name ("k", Global 0, at) in
  let read : Ast.expression = Member { receiver = k; key = "tag"; position = at; span = { start_offset = 0; end_offset = 5 } } in
  let read_union (e : Ast.expression) = match e with Member { receiver = Name ("k", _, _); key = "tag"; _ } -> Some piece_union | _ -> None in
  let receiver_of operator left right side =
    match Union_facts.compared_tag_receiver ~operator ~tag_union:read_union left right side with
    | Some (Name (name, _, _)) -> name
    | Some _ -> "another"
    | None -> "none"
  in
  check_text "a tag read compared with a written tag is read by its receiver" (receiver_of Strict_equal read (Text "Word") read) "k";
  check_text "either way round" (receiver_of Strict_not_equal (Text "Word") read read) "k";
  check_text "near miss: the written tag's side is no tag read" (receiver_of Strict_equal read (Text "Word") (Text "Word")) "none";
  check_text "near miss: a tag read in an order is not compiled there" (receiver_of Less read (Text "Word") read) "none";
  check_text "near miss: a tag read beside a tag no variant has is not compiled there" (receiver_of Strict_equal read (Text "Wurd") read) "none";
  check_text "the tag's type in every union record is Union_facts.tag_shape"
    (string_of_bool (Kava_types.equal (List.assoc "tag" (Union_facts.record_fields piece_union)) Union_facts.tag_shape)) "true";
  check_text "a tag never meets an integer: a union's kind is no i64"
    (string_of_bool (Value_kind.equal (Option.get (Value_kind.of_shape (Union piece_union))) Value_kind.Integer)) "false";
  (* A literal's parts: the tag's number, the written fields, then 0s. *)
  let parts = Union_facts.literal_parts (Union_facts.record_fields piece_union) [ Field { key = "tag"; value = Text "Break" }; Field { key = "start"; value = Number (3.0, Integer, { line = 1; column = 1; offset = 0; origin = Written }) } ] in
  check_text "a literal's parts as its union record's"
    (String.concat ", "
       (List.map
          (function
            | Ast.Field { key; value = Number (f, _, _) } -> Printf.sprintf "%s %g" key f
            | Ast.Field { key; value = Boolean b } -> Printf.sprintf "%s %b" key b
            | Ast.Field { key; _ } -> key ^ " ?"
            | Ast.Object_spread _ -> "spread")
          parts))
    "tag 0, start 3, len 0, width 0, last false"

let main_of body = "function main(): void {\n" ^ body ^ "}\nmain();\n"

let () =
  (* Value records hold every union of a program that passes them, keeps
     them in arrays and records, and compares their tags. *)
  let text =
    piece ^ "type Pen = { x: number, last: Fit };\n" ^ fit
    ^ main_of
        "  const ps: Piece[] = [];\n  ps.push({ tag: \"Break\", start: 1 });\n  let pen: Pen = { x: 0, last: { tag: \"NoRoom\" } };\n  for (const p of ps) {\n    if (p.tag === \"Break\") pen = { x: pen.x + 1, last: { tag: \"Prefix\", len: p.start } };\n  }\n  const l = pen.last;\n  console.log(l.tag === \"Prefix\" ? l.len : 0);\n"
  in
  let read, facts, escapes = analysed text in
  check_text "unions in locals, a record's field and an array: values"
    (String.trim (Value_records.dump (Value_records.of_program read facts)))
    "{last, len, start, tag, width} -> value\n{last, x} -> value\n{len, tag} -> value";
  check_text "no union literal is an Escapes site (a union holds no heap)"
    (string_of_int (List.length (List.filter (fun (s : Escapes.site) -> s.form = Object_literal) (Escapes.sites escapes)))) "0";
  check_text "near miss: a Map's value makes the union record a reference (an object, still lowered)"
    (let text = fit ^ main_of "  const m: Map<string, Fit> = new Map();\n  m.set(\"a\", { tag: \"Prefix\", len: 4 });\n  const k = m.get(\"a\");\n  console.log(k.tag === \"Prefix\" ? k.len : 0);\n" in
     let read, facts, _ = analysed text in
     String.trim (Value_records.dump (Value_records.of_program read facts)) ^ " / " ^ outcome text)
    "{len, tag} -> reference: a literal in a place the allow-list doesn't name (4:3) / compiled"

let () =
  (* Arrays of unions, and of records holding one, hold their items inline
     (Value_records' rule 6), beside an array a method makes hold objects. *)
  let dump text =
    let read, facts, _ = analysed text in
    String.trim (Value_records.dump (Value_records.of_program read facts))
  in
  let pens = "type Pen = { x: number, last: Fit };\n" ^ fit in
  check_text "an array of unions and an array of records holding one: inline"
    (dump (pens ^ main_of "  const fs: Fit[] = [{ tag: \"NoRoom\" }];\n  fs.push({ tag: \"Prefix\", len: 2 });\n  const ps: Pen[] = [];\n  for (const f of fs) ps.push({ x: 1, last: f });\n  fs[0] = ps[1].last;\n  const l = fs[0];\n  console.log(l.tag === \"Prefix\" ? l.len : 0, ps.length);\n"))
    "{last, x} -> value\n{len, tag} -> value";
  check_text "near miss: an array of unions given unshift holds objects"
    (dump (fit ^ main_of "  const fs: Fit[] = [{ tag: \"NoRoom\" }];\n  fs.push({ tag: \"Prefix\", len: 2 });\n  fs.unshift({ tag: \"Prefix\", len: 5 });\n  const l = fs[0];\n  console.log(l.tag === \"Prefix\" ? l.len : 0);\n"))
    "{len, tag} -> value; its arrays hold objects: a use of its array rule 6 doesn't name (5:3)"

let () =
  (* The lowering's refusals, each beside its near miss. *)
  let k = "const k: Fit = { tag: \"NoRoom\" };\n" in
  check_text "printing a union" (outcome (fit ^ k ^ "console.log(k);\n")) "printing an object";
  check_text "near miss: printing its tag compared" (outcome (fit ^ k ^ "console.log(k.tag === \"NoRoom\");\n")) "compiled";
  check_text "a tag used as a string" (outcome (fit ^ k ^ "const s: string = k.tag;\nconsole.log(s);\n"))
    "a union's tag used as a string (compare it with a written tag, `u.tag === \"A\"`)";
  check_text "a tag in a template" (outcome (fit ^ k ^ "console.log(`${k.tag}`);\n"))
    "a union's tag used as a string (compare it with a written tag, `u.tag === \"A\"`)";
  check_text "a tag ordered is kava's refusal, never the lowering's crash"
    (outcome (fit ^ k ^ "console.log(k.tag < \"Zebra\");\n"))
    "kava refused: type: wrong: `k.tag < \"Zebra\"` orders a union's tag, which names a variant and has no order of its own: compare a tag with `===` or `!==`, not `<` (line 3, column 13)";
  check_text "near miss: a tag compared either way round" (outcome (fit ^ k ^ "console.log(\"Prefix\" !== k.tag);\n")) "compiled";
  check_text "one field name, two types across the variants"
    (outcome "type T = { tag: \"A\", n: i64 } | { tag: \"B\", n: number };\nfunction f(t: T): number {\n  return t.tag === \"A\" ? toNumber(t.n) : t.n;\n}\nconsole.log(f({ tag: \"B\", n: 1.5 }));\n")
    "a union whose variants give the field `n` two types (one name holds one type across a union's variants: rename one of them)";
  check_text "near miss: one name, one type"
    (outcome "type T = { tag: \"A\", n: i64 } | { tag: \"B\", n: i64 };\nfunction f(t: T): i64 {\n  return t.n;\n}\nconsole.log(f({ tag: \"B\", n: 1 }));\n")
    "compiled"

let () =
  Printf.printf "WASM UNIONS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
