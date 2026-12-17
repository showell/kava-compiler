(* Tagged unions (docs/LANGUAGE.md, "Tagged unions"; the design is the
   unions lane's): each rule beside its near miss, the refusal's step,
   place and text whole. It prints `UNIONS: N of N cases`. *)

open Middle

let failures = ref 0
let checks = ref 0

let same_text name actual expected =
  incr checks;
  if actual <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got:      %S\n  expected: %S\n" name actual expected
  end

let place (p : Lexer.source_position) = Printf.sprintf "%d:%d" p.line p.column

let outcome text =
  match Kava_program.typed ~file:"t.kava" text with
  | Ok _ -> "accepted"
  | Error (refusal : Refusal.t) -> Printf.sprintf "%s %s %s" (Refusal.step_word refusal.rule) (place refusal.position) refusal.why

let accepted name text = same_text name (outcome text) "accepted"
let refused name text expected = same_text name (outcome text) expected

let program lines = String.concat "\n" lines ^ "\n"

(* ---- Reading a union: the alias, its variants and their fields ---- *)

let fit = "type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };"

let () =
  accepted "a union of a bare variant and one with a field" (program [ fit; "console.log(1);" ]);
  accepted "near miss: three bare variants, fields of every scalar type, a field named by a scalar's alias"
    (program
       [ "type End = { tag: \"Empty\" } | { tag: \"Space\" } | { tag: \"Other\" };"; "type Code = i32;";
         "type Piece = { tag: \"Word\", start: i64, width: number, last: boolean } | { tag: \"Break\", start: Code };"; "console.log(1);" ]);
  refused "a union outside an alias" (program [ "function f(x: { tag: \"a\" } | { tag: \"b\" }): i32 {"; "  return 1;"; "}"; "console.log(f({ tag: \"a\" }));" ]) 
    "reader 1:22 wrong: a string literal is a type only as a union variant's `tag`, written first, in a type alias: `type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`";
  refused "a variant whose tag isn't first" (program [ "type T = { len: i64, tag: \"a\" } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 1:27 wrong: a string literal is a type only as a union variant's `tag`, written first, in a type alias: `type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`";
  refused "a tag that isn't a literal" (program [ "type T = { tag: string } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 1:17 wrong: a union variant's `tag` is a string literal, `tag: \"Name\"`, not a type: write the literal it holds";
  refused "a union of scalars" (program [ "type T = string | number;"; "console.log(1);" ]) 
    "reader 1:17 not built yet: a union of anything but records tagged by their first field: a union is `type T = { tag: \"A\", ... } | { tag: \"B\", ... };`";
  refused "two variants of one tag" (program [ "type T = { tag: \"a\" } | { tag: \"a\", n: i64 };"; "console.log(1);" ]) 
    "reader 1:32 wrong: the union `T` has two variants tagged \"a\": a tag names one variant: rename one, or join their fields";
  refused "a variant writing its tag twice" (program [ "type T = { tag: \"a\", tag: string } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 1:12 wrong: a variant of `T` writes `tag` twice: a variant's tag is written once, first";
  refused "a variant with no tag after the first" (program [ "type T = { tag: \"a\" } | { n: i64 };"; "console.log(1);" ]) 
    "reader 1:25 wrong: every variant of the union `T` is a record whose first field is its `tag`, a string literal: `{ tag: \"Name\", ... }`";
  refused "one variant" (program [ "type T = { tag: \"a\", n: i64 };"; "console.log(1);" ]) 
    "reader 1:17 wrong: `T` has one variant, \"a\", so it is a record: drop its `tag`, or write a second variant after `|`";
  refused "a string field" (program [ "type T = { tag: \"a\", name: string } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 1:6 not built yet: the union `T`'s variant \"a\" has the field `name` of type `string`, and a union's fields are numbers, i32s, i64s or booleans for now: keep the string beside the union instead";
  refused "a union's field" (program [ fit; "type T = { tag: \"a\", fit: Fit } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 2:6 not built yet: the union `T`'s variant \"a\" has the field `fit` of type `Fit`, and a union's fields are numbers, i32s, i64s or booleans for now: keep the Fit beside the union instead";
  refused "an array field" (program [ "type T = { tag: \"a\", xs: i64[] } | { tag: \"b\" };"; "console.log(1);" ]) 
    "reader 1:6 not built yet: the union `T`'s variant \"a\" has the field `xs` of type `i64[]`, and a union's fields are numbers, i32s, i64s or booleans for now: keep the i64[] beside the union instead"

let () =
  Printf.printf "UNIONS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
