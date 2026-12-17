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

(* ---- Typing: literals, narrowing by names, its kills, and the refusals ---- *)

let fit_type = fit ^ "\n"
let piece_type = "type Piece = { tag: \"Word\", start: i64, len: i64, width: number } | { tag: \"Break\", start: i64 };\n"
let pen_types = "type Prev = { tag: \"LineStart\" } | { tag: \"After\", char: i32 };\ntype Pen = { x: number, prev: Prev };\n"

let () =
  accepted "narrowed by an early return" (fit_type ^ "function f(kept: Fit): i64 {\n  if (kept.tag === \"NoRoom\") return 0;\n  return kept.len;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }));\n");
  refused "a payload read with no test" (fit_type ^ "function f(kept: Fit): i64 {\n  return kept.len;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }));\n")
    "typing 3:10 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  accepted "a let given variants in a loop, narrowed after it" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"NoRoom\" };\n  for (let i: i64 = 0; i < n; i++) {\n    if (i > 2) kept = { tag: \"Prefix\", len: i };\n  }\n  if (kept.tag === \"NoRoom\") return -1;\n  return kept.len;\n}\nconsole.log(f(5));\n");
  refused "a loop that reads a narrowed field, then gives the name a value" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: 1 };\n  let s: i64 = 0;\n  if (kept.tag === \"Prefix\") {\n    for (let i: i64 = 0; i < n; i++) {\n      s = s + kept.len;\n      kept = { tag: \"NoRoom\" };\n    }\n  }\n  return s;\n}\nconsole.log(f(2));\n")
    "typing 7:15 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  refused "a write in the second iteration only, read under a test before the loop" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: 1 };\n  let s: i64 = 0;\n  if (kept.tag === \"Prefix\") {\n    for (let i: i64 = 0; i < n; i++) {\n      s = s + kept.len;\n      if (i > 0) kept = { tag: \"NoRoom\" };\n    }\n  }\n  return s;\n}\nconsole.log(f(2));\n")
    "typing 7:15 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  accepted "near miss: the test inside the loop" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: 1 };\n  let s: i64 = 0;\n  for (let i: i64 = 0; i < n; i++) {\n    if (kept.tag === \"Prefix\") s = s + kept.len;\n    kept = { tag: \"NoRoom\" };\n  }\n  return s;\n}\nconsole.log(f(2));\n");
  refused "an assignment between the test and the read" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: n };\n  if (kept.tag === \"Prefix\") {\n    kept = { tag: \"NoRoom\" };\n    return kept.len;\n  }\n  return 0;\n}\nconsole.log(f(1));\n")
    "typing 6:12 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  refused "a write inside the right side of &&" (fit_type ^ "function touch(b: boolean): boolean {\n  return b;\n}\nfunction f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: n };\n  if (kept.tag === \"Prefix\" && touch((kept = { tag: \"NoRoom\" }).tag === \"NoRoom\")) return kept.len;\n  return 0;\n}\nconsole.log(f(1));\n")
    "typing 7:91 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  refused "a closure that gives the name a value" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"NoRoom\" };\n  const reset = (): void => { kept = { tag: \"NoRoom\" }; };\n  if (kept.tag === \"Prefix\") { reset(); return kept.len; }\n  return 0;\n}\nconsole.log(f(1));\n")
    "typing 5:48 type: wrong: `kept.len`: a function gives `kept` a value, so a test of its tag can't hold where the field is read: give it its values in the code that declares it, or bind the value to a `const` first";
  refused "a closure reading a field after the name is given a value" (fit_type ^ "function f(n: i64): i64 {\n  let kept: Fit = { tag: \"Prefix\", len: n };\n  if (kept.tag === \"Prefix\") {\n    const g = (): i64 => kept.len;\n    kept = { tag: \"NoRoom\" };\n    return g();\n  }\n  return 0;\n}\nconsole.log(f(1));\n")
    "typing 5:26 type: fact left out: `kept.len`: only the \"Prefix\" variant of `Fit` has `len`: test `kept.tag === \"Prefix\"` first, and read `kept.len` where the test holds";
  refused "a field read through a path" (pen_types ^ "function g(pen: Pen): number {\n  return pen.prev.tag === \"LineStart\" ? pen.x : pen.x + pen.prev.char;\n}\nconsole.log(g({ x: 1, prev: { tag: \"LineStart\" } }));\n")
    "typing 4:57 type: fact left out: `pen.prev.char` reads a union's field through `pen.prev`, which no test narrows: bind it to a name first, `const prev = pen.prev;`, then test `prev.tag` and read `prev.char`";
  refused "an alias of the record written between the test and the read: the path refusal first" (pen_types ^ "function g(pen: Pen): number {\n  const q = pen;\n  if (pen.prev.tag === \"After\") {\n    q.prev = { tag: \"LineStart\" };\n    return pen.prev.char;\n  }\n  return 0;\n}\nconsole.log(g({ x: 1, prev: { tag: \"LineStart\" } }));\n")
    "typing 7:12 type: fact left out: `pen.prev.char` reads a union's field through `pen.prev`, which no test narrows: bind it to a name first, `const prev = pen.prev;`, then test `prev.tag` and read `prev.char`";
  accepted "near miss: the path bound to a name, tested by ?:" (pen_types ^ "function g(pen: Pen): number {\n  const prev = pen.prev;\n  return prev.tag === \"LineStart\" ? pen.x : pen.x + prev.char;\n}\nconsole.log(g({ x: 1, prev: { tag: \"After\", char: 65 } }));\n");
  accepted "items of a union array, narrowed by if and else; an item read" (piece_type ^ "function w(pieces: Piece[]): number {\n  let total: number = 0;\n  for (const piece of pieces) {\n    if (piece.tag === \"Break\") {\n      total = total + 1;\n    } else {\n      total = total + piece.width;\n    }\n  }\n  return total;\n}\nconst ps: Piece[] = [];\nps.push({ tag: \"Word\", start: 0, len: 2, width: 3.5 });\nps.push({ tag: \"Break\", start: 3 });\nconsole.log(w(ps), ps[0].tag);\n");
  refused "a new name for a narrowed one carries no fact" (piece_type ^ "function w(pieces: Piece[]): number {\n  let total: number = 0;\n  for (const piece of pieces) {\n    if (piece.tag === \"Word\") {\n      const word = piece;\n      total = total + word.width;\n    }\n  }\n  return total;\n}\nconsole.log(w([]));\n")
    "typing 7:23 type: fact left out: `word.width`: only the \"Word\" variant of `Piece` has `width`: test `word.tag === \"Word\"` first, and read `word.width` where the test holds";
  accepted "bare variants by ?:, && and !==; a field every narrowed variant has; ||" ("type End = { tag: \"Empty\" } | { tag: \"Space\" } | { tag: \"Other\" };\ntype Piece = { tag: \"Word\", start: i64, len: i64, width: number } | { tag: \"Break\", start: i64 };\nfunction h(b: boolean, e: End): boolean {\n  return b && e.tag !== \"Space\";\n}\nfunction f(p: Piece): i64 {\n  if (p.tag === \"Word\" || p.tag === \"Break\") return p.start;\n  return 0;\n}\nlet e: End = { tag: \"Empty\" };\ne = 1 > 0 ? { tag: \"Space\" } : { tag: \"Other\" };\nconsole.log(h(true, e), f({ tag: \"Break\", start: 1 }));\n");
  refused "a tag compared with no tag of the union" (fit_type ^ "function f(kept: Fit): boolean {\n  return kept.tag === \"Prefx\";\n}\nconsole.log(f({ tag: \"NoRoom\" }));\n")
    "typing 3:10 type: wrong: `kept.tag === \"Prefx\"` is always false: `Fit` has no variant \"Prefx\"; its tags are \"NoRoom\", \"Prefix\"";
  refused "a literal of no variant" (fit_type ^ "const k: Fit = { tag: \"Prefx\", len: 1 };\nconsole.log(k.tag);\n")
    "typing 2:7 type: wrong: `Fit` has no variant \"Prefx\": its tags are \"NoRoom\", \"Prefix\"";
  refused "a literal lacking a field" (fit_type ^ "const k: Fit = { tag: \"Prefix\" };\nconsole.log(k.tag);\n")
    "typing 2:7 type: wrong: this `Fit` tagged \"Prefix\" lacks its field `len`: write `len: ...`";
  refused "a literal with a field its variant lacks" (fit_type ^ "const k: Fit = { tag: \"NoRoom\", len: 1 };\nconsole.log(k.tag);\n")
    "typing 2:7 type: wrong: this `Fit` tagged \"NoRoom\" has a field `len`, which that variant lacks: drop it, or tag it with a variant that has it";
  refused "a tag that is no literal" (fit_type ^ "const t: string = \"NoRoom\";\nconst k: Fit = { tag: t };\nconsole.log(k.tag);\n")
    "typing 3:7 type: wrong: a `Fit` is written with its tag first, a string literal, and its fields after it, with no spread: `{ tag: \"NoRoom\", ... }`";
  refused "a spread into a union" (fit_type ^ "const k: Fit = { tag: \"Prefix\", len: 2 };\nconst j: Fit = { ...k };\nconsole.log(j.tag);\n")
    "typing 3:7 type: wrong: a `Fit` is written with its tag first, a string literal, and its fields after it, with no spread: `{ tag: \"NoRoom\", ... }`";
  refused "a union's field written" (fit_type ^ "function f(kept: Fit): i64 {\n  if (kept.tag === \"Prefix\") { kept.len = 2; return kept.len; }\n  return 0;\n}\nconsole.log(f({ tag: \"NoRoom\" }));\n")
    "typing 3:32 type: wrong: `kept.len` changes a field of a `Fit`, and a union is a value that can't change: build a new one, `{ tag: ..., ... }`, and give it to the name";
  accepted "near miss: a record's union field given a new union" (pen_types ^ "function g(pen: Pen): void {\n  pen.prev = { tag: \"After\", char: 66 };\n}\nconst p: Pen = { x: 0, prev: { tag: \"LineStart\" } };\ng(p);\nconsole.log(p.prev.tag);\n");
  refused "two unions compared" (fit_type ^ "function f(a: Fit, b: Fit): boolean {\n  return a === b;\n}\nconsole.log(f({ tag: \"NoRoom\" }, { tag: \"NoRoom\" }));\n")
    "typing 3:10 type: wrong: `a === b` compares unions, which are values with no identity: compare their tags, `.tag`, and their fields";
  refused "a switch on a union's tag, holding a nested switch's break and a loop's continue" (fit_type ^ "function f(a: Fit, n: i64): i64 {\n  let s: i64 = 0;\n  for (let i: i64 = 0; i < n; i++) {\n    switch (a.tag) {\n      case \"NoRoom\":\n        switch (i) {\n          case 0: break;\n        }\n        continue;\n      case \"Prefix\":\n        s = s + 1;\n    }\n  }\n  return s;\n}\nconsole.log(f({ tag: \"NoRoom\" }, 2));\n")
    "typing 5:13 type: not built yet: a `switch` on `a.tag`, a `Fit`'s tag, isn't built: test it with if and else, `if (a.tag === \"NoRoom\") { ... } else { ... }`";
  refused "lent on a union" (fit_type ^ "function f(lent a: Fit): i64 {\n  return 1;\n}\nconst k: Fit = { tag: \"NoRoom\" };\nconsole.log(f(lent k));\n")
    "typing 2:17 wrong: `lent` on `a`, a Fit, does nothing, since a union is copied: drop it, `a: Fit`";
  refused "a union where an i64 is wanted" (fit_type ^ "function f(n: i64): i64 {\n  return n;\n}\nconst k: Fit = { tag: \"NoRoom\" };\nconsole.log(f(k));\n")
    "typing 6:15 type: `k` is Fit, and `f`'s parameter `n` is i64: type `f`'s parameter `n` as `Fit`";
  refused "a pattern taking a union apart" (fit_type ^ "const k: Fit = { tag: \"Prefix\", len: 2 };\nconst { tag } = k;\nconsole.log(tag);\n")
    "typing 3:7 type: not built yet: a pattern taking a `Fit` apart isn't built: read its fields by name, after a test of its tag";
  accepted "untyped JavaScript's tagged objects stay JavaScript's" ("function f(k) {\n  return k.kind === \"A\" ? 1 : k.len;\n}\nconsole.log(f({ kind: \"B\", len: 2 }));\n")

(* ---- Ownership: a union is a value, copied ---- *)

let () =
  accepted "an owned array of unions, filled, returned and lent; its items walked" (piece_type ^ "function make(n: i64): own Piece[] {\n  own const ps: Piece[] = [];\n  for (let i: i64 = 0; i < n; i++) ps.push({ tag: \"Break\", start: i });\n  return ps;\n}\nfunction total(lent ps: Piece[]): i64 {\n  let s: i64 = 0;\n  for (const p of ps) s = s + p.start;\n  return s;\n}\nown const ps = make(3);\nconsole.log(total(lent ps));\n");
  accepted "an item kept, and one union pushed twice: a union is copied" (piece_type ^ "function f(ps: Piece[]): i64 {\n  const p = ps[0];\n  return p.tag === \"Break\" ? p.start : 0;\n}\nconst ps: Piece[] = [];\nconst p: Piece = { tag: \"Break\", start: 1 };\nps.push(p);\nps.push(p);\nconsole.log(f(ps), ps.length);\n");
  refused "own on a union" (fit_type ^ "own const k: Fit = { tag: \"NoRoom\" };\nconsole.log(k.tag);\n")
    "typing 2:11 wrong: `own` on `k`, a Fit, does nothing, since a union is copied: drop it, `const k`"

(* ---- A tag ordered (the review's finding 1) ---- *)

let () =
  refused "a tag ordered against a literal no variant has"
    (fit_type ^ "function f(k: Fit): boolean {\n  return k.tag < \"Zebra\";\n}\nconsole.log(f({ tag: \"NoRoom\" }));\n")
    "typing 3:10 type: wrong: `k.tag < \"Zebra\"` orders a union's tag, which names a variant and has no order of its own: compare a tag with `===` or `!==`, not `<`";
  refused "a tag ordered, the literal first, against a tag"
    (fit_type ^ "function f(k: Fit): boolean {\n  return \"Prefix\" >= k.tag;\n}\nconsole.log(f({ tag: \"NoRoom\" }));\n")
    "typing 3:19 type: wrong: `\"Prefix\" >= k.tag` orders a union's tag, which names a variant and has no order of its own: compare a tag with `===` or `!==`, not `>=`";
  accepted "near miss: the tag compared with ==="
    (fit_type ^ "function f(k: Fit): boolean {\n  return k.tag === \"Prefix\";\n}\nconsole.log(f({ tag: \"NoRoom\" }));\n")

(* ---- break and continue leave the rest of a block (the review's finding 2) ---- *)

let () =
  accepted "a continue leaves the loop's body: the rest narrowed"
    (fit_type ^ "function f(xs: Fit[]): i64 {\n  let t: i64 = 0;\n  for (const x of xs) {\n    if (x.tag !== \"Prefix\") continue;\n    t = t + x.len;\n  }\n  return t;\n}\nconsole.log(f([{ tag: \"Prefix\", len: 2 }, { tag: \"NoRoom\" }]));\n");
  refused "near miss: the same guard with no continue"
    (fit_type ^ "function f(xs: Fit[]): i64 {\n  let t: i64 = 0;\n  for (const x of xs) {\n    if (x.tag !== \"Prefix\") t = t - 1;\n    t = t + x.len;\n  }\n  return t;\n}\nconsole.log(f([{ tag: \"Prefix\", len: 2 }, { tag: \"NoRoom\" }]));\n")
    "typing 6:13 type: fact left out: `x.len`: only the \"Prefix\" variant of `Fit` has `len`: test `x.tag === \"Prefix\"` first, and read `x.len` where the test holds";
  accepted "a break, in a block of its own, leaves the loop"
    (fit_type ^ "function f(xs: Fit[]): i64 {\n  let t: i64 = 0;\n  for (let i: i64 = 0; i < xs.length; i++) {\n    const x = xs[i];\n    if (x.tag === \"NoRoom\") {\n      t = t - 1;\n      break;\n    }\n    t = t + x.len;\n  }\n  return t;\n}\nconsole.log(f([{ tag: \"Prefix\", len: 2 }, { tag: \"NoRoom\" }]));\n");
  accepted "a break in a switch's case leaves the case"
    (fit_type ^ "function f(x: Fit, n: i64): i64 {\n  let t: i64 = 0;\n  switch (n) {\n    case 1:\n      if (x.tag !== \"Prefix\") break;\n      t = x.len;\n      break;\n    default:\n      t = -1;\n  }\n  return t;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }, 1));\n");
  refused "near miss: a labelled break narrows nothing after it"
    (fit_type ^ "function f(x: Fit): i64 {\n  let t: i64 = 0;\n  block: {\n    if (x.tag !== \"Prefix\") break block;\n    t = x.len;\n  }\n  return t;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }));\n")
    "typing 6:9 type: fact left out: `x.len`: only the \"Prefix\" variant of `Fit` has `len`: test `x.tag === \"Prefix\"` first, and read `x.len` where the test holds";
  refused "near miss: the facts a continue made die with the loop"
    (fit_type ^ "function f(xs: Fit[], k: Fit): i64 {\n  let t: i64 = 0;\n  for (const x of xs) {\n    if (k.tag !== \"Prefix\") continue;\n    t = t + x.tag.length;\n  }\n  return t + k.len;\n}\nconsole.log(f([], { tag: \"NoRoom\" }));\n")
    "typing 8:14 type: fact left out: `k.len`: only the \"Prefix\" variant of `Fit` has `len`: test `k.tag === \"Prefix\"` first, and read `k.len` where the test holds"

(* ---- An assignment reads its value under the fact (the review's finding 3) ---- *)

let () =
  accepted "the assigned value reads the name's field under its fact"
    (fit_type ^ "function f(k: Fit): i64 {\n  if (k.tag === \"Prefix\") {\n    k = { tag: \"Prefix\", len: k.len + 1 };\n    return 1;\n  }\n  return 0;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }));\n");
  accepted "a loop's test narrows the value its body assigns"
    (fit_type ^ "function f(n: i64): i64 {\n  let k: Fit = { tag: \"Prefix\", len: n };\n  let steps: i64 = 0;\n  while (k.tag === \"Prefix\") {\n    k = k.len > 1 ? { tag: \"Prefix\", len: k.len - 1 } : { tag: \"NoRoom\" };\n    steps = steps + 1;\n  }\n  return steps;\n}\nconsole.log(f(3));\n");
  refused "near miss: the field read after the assignment"
    (fit_type ^ "function f(k: Fit): i64 {\n  if (k.tag === \"Prefix\") {\n    k = { tag: \"Prefix\", len: 1 };\n    return k.len;\n  }\n  return 0;\n}\nconsole.log(f({ tag: \"Prefix\", len: 3 }));\n")
    "typing 5:12 type: fact left out: `k.len`: only the \"Prefix\" variant of `Fit` has `len`: test `k.tag === \"Prefix\"` first, and read `k.len` where the test holds"

(* ---- Each refusal names a fix that works (the review's finding 5) ---- *)

let () =
  refused "a union literal with no type, given to a union's place"
    (fit_type ^ "const lit = { tag: \"Prefix\", len: 3 };\nconst k: Fit = lit;\nconsole.log(k.tag);\n")
    "typing 3:16 type: `lit` has no known type (it is an object written with no type), and `k` is Fit: give `lit` its union type where it is written: `const lit: Fit = { tag: ..., ... }`";
  accepted "near miss: the literal typed where it is written, as the message says"
    (fit_type ^ "const lit: Fit = { tag: \"Prefix\", len: 3 };\nconst k: Fit = lit;\nconsole.log(k.tag);\n");
  accepted "a Map's union value compared with undefined, as a record's may be"
    (fit_type ^ "const m: Map<string, Fit> = new Map();\nm.set(\"a\", { tag: \"NoRoom\" });\nconsole.log(m.get(\"a\") !== undefined);\n");
  refused "a class's field of a union type"
    (fit_type ^ "class C {\n  prev: Fit = { tag: \"Prefix\", len: 4 };\n}\nconsole.log(new C().prev.tag);\n")
    "typing 3:3 type: not built yet: `C`'s field `prev` is a `Fit`, and a class's field of a union type isn't built: keep the union outside the class, in a local or in a record of its own"

(* ---- inout on a union, and a string literal type outside a tag (the review's finding 7) ---- *)

let () =
  refused "inout on a union"
    (fit_type ^ "function f(inout k: Fit): i64 {\n  return k.tag === \"NoRoom\" ? 0 : 1;\n}\nlet k: Fit = { tag: \"Prefix\", len: 1 };\nconsole.log(f(inout k));\n")
    "typing 2:18 wrong: `inout` on `k`, a Fit, can't reach the caller, since a call can't change a union: drop `inout` and return the new value, `f(k: Fit): Fit`";
  accepted "near miss: the new union returned and given to the name"
    (fit_type ^ "function f(k: Fit): Fit {\n  return { tag: \"NoRoom\" };\n}\nlet k: Fit = { tag: \"Prefix\", len: 1 };\nk = f(k);\nconsole.log(k.tag);\n");
  refused "a string literal type as a parameter's type"
    "function f(mode: \"fast\"): i64 {\n  return 1;\n}\nconsole.log(f(\"fast\"));\n"
    "reader 1:18 wrong: a string literal is a type only as a union variant's `tag`, written first, in a type alias: `type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`";
  refused "a string literal type as a record's field other than a variant's tag"
    "type R = { mode: \"fast\", n: i64 };\nconsole.log(1);\n"
    "reader 1:18 wrong: a string literal is a type only as a union variant's `tag`, written first, in a type alias: `type Fit = { tag: \"NoRoom\" } | { tag: \"Prefix\", len: i64 };`";
  accepted "near miss: the field a string"
    "type R = { mode: string, n: i64 };\nconsole.log(1);\n"

(* ---- A field every variant has (Steve, 12-17: the review's finding 6) ---- *)

let () =
  accepted "a field every variant has, at one type, read with no tag test"
    (piece_type ^ "function f(p: Piece): i64 {\n  return p.start;\n}\nconsole.log(f({ tag: \"Break\", start: 1 }));\n");
  refused "near miss: a field one variant lacks"
    (piece_type ^ "function f(p: Piece): i64 {\n  return p.len;\n}\nconsole.log(f({ tag: \"Break\", start: 1 }));\n")
    "typing 3:10 type: fact left out: `p.len`: only the \"Word\" variant of `Piece` has `len`: test `p.tag === \"Word\"` first, and read `p.len` where the test holds";
  refused "near miss: a field two variants give two types"
    ("type T = { tag: \"A\", n: i64 } | { tag: \"B\", n: number };\nfunction f(t: T): i64 {\n  return t.n;\n}\nconsole.log(f({ tag: \"A\", n: 1 }));\n")
    "typing 3:10 type: fact left out: `t.n`: the variants of `T` give `n` different types: test `t.tag` first, and read `t.n` where the variants left give it one type"

(* ---- inout on a union the function gives a new value (ownership's message) ---- *)

let () =
  refused "inout on a union the function gives a new value"
    (fit_type ^ "function f(inout k: Fit): void {\n  k = { tag: \"NoRoom\" };\n}\nlet k: Fit = { tag: \"Prefix\", len: 1 };\nf(inout k);\nconsole.log(k.tag);\n")
    "typing 2:18 wrong: `inout` on `k`, a Fit, can't reach the caller, since a call can't change a union: drop `inout` and return the new value, `f(k: Fit): Fit`";
  refused "near miss: inout on a number the function gives a new value, the same message"
    "function f(inout n: i64): void {\n  n = 2;\n}\nlet n: i64 = 1;\nf(inout n);\nconsole.log(n);\n"
    "typing 1:18 wrong: `inout` on `n`, an i64, can't reach the caller, since a call can't change a scalar: drop `inout` and return the new value, `f(n: i64): i64`";
  refused "near miss: inout on a record given a new value keeps \"change it in place\""
    ("type P = { x: number };\nfunction f(inout p: P): void {\n  p = { x: 2 };\n}\nlet p: P = { x: 1 };\nf(inout p);\nconsole.log(p.x);\n")
    "found 3:3 `p` is lent for change (`inout`): a new value wouldn't reach the caller, so change it in place"

let () =
  Printf.printf "UNIONS: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
