(* The typing leaves' unit cases (middle/: Typing_facts and Trap, Known,
   Typing_shapes, Typing_texts, Class_table, Class_checks): each Roc test
   block of the modules they answer for, the same input and the same
   answer; refusal texts copied byte for byte from the corpus's strip
   refusals (oracles/middle/programs/**/*.strip.refusal), which the Roc
   wrote; and each refused case beside an accepted near miss. It prints
   each module's count of cases, then `TYPING LEAVES: N of N cases`. *)

open Middle

let failures = ref 0
let checks = ref 0
let module_counts : (string * int ref) list ref = ref []

(* The module the cases below count for. *)
let counted = ref (ref 0)

let section name =
  let count = ref 0 in
  module_counts := (name, count) :: !module_counts;
  counted := count

let check name ok =
  incr checks;
  incr !counted;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let same_text name actual expected =
  incr checks;
  incr !counted;
  if actual <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got:      %S\n  expected: %S\n" name actual expected
  end

let refuses name f = check name (match f () with _ -> false | exception Invalid_argument _ -> true)

let written_at offset : Lexer.source_position = { line = 1; column = offset + 1; offset; origin = Written }
let desugared_at offset : Lexer.source_position = { line = 1; column = offset + 1; offset; origin = Desugared }

(* ---- Typing_facts and Trap ---- *)

let () =
  section "typing_facts";
  let facts = Typing_facts.nothing_proved in
  check "nothing proved holds nothing"
    (Typing_facts.Position_map.is_empty facts.binding_shapes && Typing_facts.Site_map.is_empty facts.operation_shapes
    && Typing_facts.Function_map.is_empty facts.signatures && facts.first_declared_field = None);
  let one = Typing_facts.binding_added facts (written_at 4) Number in
  same_text "a binding added is found by its offset, its line aside"
    (match Typing_facts.Position_map.find_opt { (written_at 4) with line = 3 } one.binding_shapes with Some shape -> Kava_types.spelling shape | None -> "none")
    "number";
  refuses "a binding's key twice is refused" (fun () -> Typing_facts.binding_added one { (written_at 4) with line = 9 } Text);
  check "near miss: another offset is a new key" (Typing_facts.Position_map.cardinal (Typing_facts.binding_added one (written_at 5) Text).binding_shapes = 2);
  refuses "a Desugared position is no key" (fun () -> Typing_facts.binding_added facts (desugared_at 7) Number);
  let site operation offset : Typing_facts.site = { operation; position = written_at offset } in
  let member = Typing_facts.operation_added facts (site Member_read 3) (Whole I32) in
  refuses "an operation's site twice is refused" (fun () -> Typing_facts.operation_added member (site Member_read 3) Number);
  check "near miss: another operation at one offset is a new site (a compound's implied read beside its Binary)"
    (Typing_facts.Site_map.cardinal (Typing_facts.operation_added member (site Binary_operation 3) Number).operation_shapes = 2);
  let signature : Typing_facts.signature = { name = Some "f"; position = written_at 0; parameters = []; result = None } in
  let signed = Typing_facts.signature_added facts 2 signature in
  refuses "a function's signature twice is refused" (fun () -> Typing_facts.signature_added signed 2 signature);
  check "near miss: a named function expression's wrapper and its inner function share a position, not a number"
    (Typing_facts.Function_map.cardinal (Typing_facts.signature_added signed 3 signature).signatures = 2);
  let fielded = Typing_facts.declared_field_met (Typing_facts.declared_field_met facts (written_at 10)) (written_at 20) in
  check "the first declared field met is kept" (Option.map (fun (p : Lexer.source_position) -> p.offset) fielded.first_declared_field = Some 10);
  let anchor : Trap.anchor = { span = { start = 0; stop = 5 }; operator = written_at 2 } in
  let trap operation offset : Trap.t = { position = written_at offset; operation; anchor } in
  check "two traps at one offset of one operation are one"
    (Trap.is_same_trap (trap (Integer_trap (Overflow, I32)) 2) { (trap (Integer_trap (Overflow, I32)) 2) with anchor = { anchor with span = { start = 1; stop = 5 } } });
  check "near miss: one operation on another integer type is another trap"
    (not (Trap.is_same_trap (trap (Integer_trap (Overflow, I32)) 2) (trap (Integer_trap (Overflow, I64)) 2)));
  check "near miss: `toNumber`'s kept value and toI64's are two traps" (not (Trap.is_same_trap (trap (Kept Kept_number) 2) (trap (Kept (Kept_integer I64)) 2)));
  check "near miss: an item read and an item store at one offset are two traps" (not (Trap.is_same_trap (trap (Item_trap Indexed) 2) (trap (Item_trap Stored) 2)))

(* ---- Known ---- *)

let name text : Ast.expression = Name (text, Unresolved, written_at 0)

let () =
  section "known";
  check "a declared and an inferred value are described by their type"
    (Known.described (Declared Text) = Described_shape Text && Known.described (Plain (Whole I64)) = Described_shape (Whole I64));
  check "a literal and nothing are described as such" (Known.described Literal = Described_literal && Known.described Unassigned = Described_unassigned);
  check "an unknown value is described as untyped, whatever its reason"
    (Known.described (Known.unknown (Written (name "xs")) Caught) = Described_untyped && Known.described (Known.unknown Unnamed Builtin) = Described_untyped);
  check "unknown keeps its subject and reason"
    (match Known.unknown (Named "null") Is_undefined with Unknown { subject = Named "null"; why = Is_undefined } -> true | _ -> false)

(* ---- Typing_shapes: KavaTypingShapes.roc's test block, then each rule
   beside its near miss ---- *)

let () =
  section "typing_shapes";
  (* KavaTypingShapes.roc:183, "-0 is told from 0, which compares equal to it". *)
  check "-0 is told from 0, which compares equal to it" (Typing_shapes.is_negative_zero (-0.0) && not (Typing_shapes.is_negative_zero 0.0));
  let record = Kava_types.Record [ ("b", Whole I32); ("a", Text) ] in
  same_text "a record's name keeps its fields' written order" (Typing_shapes.written_name record) "{ b: i32, a: string }";
  same_text "near miss: its spelling sorts them" (Kava_types.spelling record) "{ a: string, b: i32 }";
  same_text "a Map's and a Set's names" (Typing_shapes.written_name (Map_of (Text, Array_of (Whole I64))) ^ " " ^ Typing_shapes.written_name (Set_of (Whole I32)))
    "Map<string, i64[]> Set<i32>";
  same_text "an integer array takes `an`" (Typing_shapes.articled_name (Array_of (Array_of (Whole I64)))) "an i64[][]";
  same_text "near miss: a number array takes `a`" (Typing_shapes.articled_name (Array_of Number)) "a number[]";
  check "i32 and i64 meet at i64, either way" (Typing_shapes.meeting_type (Whole I32) (Whole I64) = Some (Whole I64) && Typing_shapes.meeting_type (Whole I64) (Whole I32) = Some (Whole I64));
  check "i32 and number meet at number" (Typing_shapes.meeting_type (Whole I32) Number = Some Number && Typing_shapes.meeting_type Number (Whole I32) = Some Number);
  check "near miss: i64 and number meet nowhere" (Typing_shapes.meeting_type (Whole I64) Number = None && Typing_shapes.meeting_type Number (Whole I64) = None);
  check "a number type meets itself" (Typing_shapes.meeting_type (Whole I64) (Whole I64) = Some (Whole I64));
  check "near miss: a string meets nothing, itself included" (Typing_shapes.meeting_type Text Text = None);
  check "an integer literal is spelled whole and safe" (Typing_shapes.is_integer_literal 9007199254740991.0 Integer);
  check "near miss: past the safe range it is a number" (not (Typing_shapes.is_integer_literal 9007199254740992.0 Integer));
  check "near miss: `2.0` is a number" (not (Typing_shapes.is_integer_literal 2.0 Decimal));
  check "i32 holds 2147483647" (Typing_shapes.is_literal_value 2147483647.0 (Whole I32));
  check "near miss: i32 doesn't hold 2147483648, i64 does" (not (Typing_shapes.is_literal_value 2147483648.0 (Whole I32)) && Typing_shapes.is_literal_value 2147483648.0 (Whole I64));
  check "near miss: a string holds no number literal" (not (Typing_shapes.is_literal_value 1.0 Text));
  let number value spelling : Ast.expression = Number (value, spelling) in
  check "a number's default may be any number literal" (Typing_shapes.is_literal_default (number 2.5 Decimal) Number);
  check "near miss: an i32's default may not be `2.0`" (not (Typing_shapes.is_literal_default (number 2.0 Decimal) (Whole I32)));
  check "a string's and a boolean's defaults" (Typing_shapes.is_literal_default (Text "s") Text && Typing_shapes.is_literal_default (Boolean true) Boolean);
  check "near miss: a name is no literal default" (not (Typing_shapes.is_literal_default (name "k") Number));
  check "a record of scalars is read by index" (Typing_shapes.is_read_by_index record);
  check "near miss: a record holding an array is not" (not (Typing_shapes.is_read_by_index (Record [ ("xs", Array_of Number) ])));
  check "a declared i32 fits an i64 place" (Typing_shapes.is_fit (Declared (Whole I32)) (Whole I64));
  check "near miss: a declared i64 doesn't fit a number place" (not (Typing_shapes.is_fit (Declared (Whole I64)) Number));
  check "a declared array fits its own type" (Typing_shapes.is_fit (Declared (Array_of Number)) (Array_of Number));
  check "near miss: an inferred array fits no place, its own type's included" (not (Typing_shapes.is_fit (Plain (Array_of Number)) (Array_of Number)));
  check "an inferred i32 fits its own place" (Typing_shapes.is_fit (Plain (Whole I32)) (Whole I32));
  check "near miss: a literal fits no place by itself" (not (Typing_shapes.is_fit Literal Number));
  check "a declared record fits its fields in another order (equal by spelling)"
    (Typing_shapes.is_fit (Declared (Record [ ("a", Text); ("b", Whole I32) ])) record);
  check "a function's evidence is a function" (Typing_shapes.evidence (Known.unknown Unnamed Is_function) = A_function);
  check "near miss: a class is unproved" (Typing_shapes.evidence (Known.unknown Unnamed Is_class) = Unproved);
  check "an operand's provenance" (Typing_shapes.operand (Declared Text) = Typed_operand (Text, Declared_type) && Typing_shapes.operand (Plain Text) = Typed_operand (Text, Inferred_type));
  check "split answers a fresh string array" (Typing_shapes.text_method_answer "split" = Some (Array_of Text));
  check "near miss: `at` has no listed answer" (Typing_shapes.text_method_answer "at" = None);
  let parameter name shape is_rest : Typing_shapes.parameter_types = { name; shape; is_rest } in
  let rest_signature : Typing_shapes.function_types =
    { name = Some "f"; parameters = [ parameter "a" (Some Text) false; parameter "xs" (Some (Array_of (Whole I32))) true ]; result = Void_result }
  in
  check "a rest fills every argument from its place on, as its item's type"
    (Typing_shapes.filled_parameter rest_signature 5 = Some (parameter "xs" (Some (Whole I32)) true));
  check "near miss: before the rest, the argument's own parameter" (Typing_shapes.filled_parameter rest_signature 0 = Some (parameter "a" (Some Text) false));
  let plain_signature = { rest_signature with parameters = [ parameter "a" (Some Text) false ] } in
  check "near miss: with no rest, past the last there is none" (Typing_shapes.filled_parameter plain_signature 1 = None);
  check "kava's conversions are reserved, `indexOfFrom` last" (List.nth Typing_shapes.reserved_names 7 = "indexOfFrom" && List.length Typing_shapes.reserved_names = 8)

(* ---- Typing_texts: each refusal text is a corpus strip refusal's, copied
   from oracles/middle/programs (the `kava: type: ` before it and the
   `(line, column)` after it left out), which the Roc wrote ---- *)

let no_span : Ast.span = { start_offset = 0; end_offset = 0 }
let call callee arguments : Ast.expression = Call { callee; arguments = List.map (fun argument -> Ast.Single argument) arguments; position = written_at 0; span = no_span }
let member receiver key : Ast.expression = Member { receiver; key; position = written_at 0; span = no_span }
let index receiver key : Ast.expression = Index { receiver; key; position = written_at 0; span = no_span }
let binary operator left right : Ast.expression = Binary { operator; left; right; position = written_at 0; span = no_span }
let integer value : Ast.expression = Number (value, Integer)

(* The refusal of [known] held to [place], [shape], its text the
   expression's spelling. *)
let refusal ?(is_division = false) ~text known place shape =
  match Typing_texts.fit_refusal known { text; is_division; place; shape } with Some why -> why | None -> "fits"

let spelled = Expression_text.spelling

let () =
  section "typing_texts";
  same_text "a declared value of another type: the place typed as it"
    (refusal ~text:"\"x\"" (Declared Text) "`r.a`" Number)
    "`\"x\"` is string, and `r.a` is number: type `r.a` as `string`";
  same_text "a subclass's instance in its parent's place, unless the walk fits it" (refusal ~text:"B()" (Declared (Instance "B")) "`a`" (Instance "A"))
    "`B()` is B, and `a` is A: type `a` as `B`";
  same_text "a number for an i32: the rounding named" (refusal ~text:"Infinity" (Declared Number) "`n`" (Whole I32))
    "`Infinity` is number, and `n` is i32: a number may hold a fraction or NaN, so name the rounding: `toI32(Math.floor(Infinity))`";
  same_text "a division for an i32: divTrunc named too" (refusal ~is_division:true ~text:"n / 2" (Declared Number) "`half`'s result" (Whole I32))
    "`n / 2` is number, and `half`'s result is i32: a number may hold a fraction or NaN, so name the rounding: `toI32(Math.floor(n / 2))`, or `divTrunc(a, b)` for a division rounded toward zero";
  same_text "an i64 for a number: toNumber" (refusal ~text:"n" (Declared (Whole I64)) "`x`" Number)
    "`n` is i64, and `x` is number: an i64 can exceed 2^53, where a number may round it: write `toNumber(n)`";
  same_text "an array for an array of another item: exact" (refusal ~text:"a" (Declared (Array_of (Whole I32))) "`b`" (Array_of Number))
    "`a` is i32[], and `b` is number[]: an array changes in place, so its item type is exact: type `b` as `i32[]`";
  same_text "near miss: a declared i32 fits an i64 place" (refusal ~text:"a" (Declared (Whole I32)) "`b`" (Whole I64)) "fits";
  same_text "a builtin, named as written" (refusal ~text:"Number" (Known.unknown (Named "Number") Builtin) "`m`" Number)
    "`Number` has no known type (it is a builtin), and `m` is number: `Number` is a builtin kava gives no type: write a number value in its place";
  let array_call = call (name "Array") [ integer 3.0 ] in
  same_text "a global with no known answer" (refusal ~text:(spelled array_call) (Known.unknown (Written array_call) (Unanswered "Array")) "`xs`" (Array_of (Whole I64)))
    "`Array(3)` has no known type (it has no known type: `Array` has no known answer), and `xs` is i64[]: annotate where `Array(3)` comes from as `i64[]`";
  let sqrt_call = call (member (name "Math") "sqrt") [ name "n" ] in
  same_text "Math on an i64, for a number place" (refusal ~text:(spelled sqrt_call) (Known.unknown (Written sqrt_call) (Math_on_i64 "sqrt")) "`r`" Number)
    "`Math.sqrt(n)` has no known type (it is `Math.sqrt` on an i64, and an i64 can exceed 2^53, where a number may round it), and `r` is number: convert it to its type where it comes from: `toNumber(...)` of a number, or annotate its source as `number`";
  same_text "a part taken apart, the subject the value itself" (refusal ~text:"a" (Known.unknown (Named "a") Taken_apart) "`first`'s result" (Whole I64))
    "`a` has no known type (it is a part of a typed value, taken apart), and `first`'s result is i64: a pattern's names have no type: read the part from the typed value itself, a field `<value>.a` or an item `<array>[i]`";
  let sum = binary Add (name "first") (member (name "rest") "length") in
  same_text "near miss: a part inside a sum, the subject named apart" (refusal ~text:(spelled sum) (Known.unknown (Named "first") Taken_apart) "`head`'s result" (Whole I64))
    "`first + rest.length` has no known type (`first` is a part of a typed value, taken apart), and `head`'s result is i64: a pattern's names have no type: read the part from the typed value itself, a field `<value>.first` or an item `<array>[i]`";
  let value_call = call (member (name "checksum") "value") [] in
  same_text "a closure's method" (refusal ~text:(spelled value_call) (Known.unknown (Written value_call) (Closure_used { holder = Written (name "checksum"); maker = "makeChecksum" })) "the i32[]'s item" (Whole I32))
    "`checksum.value()` has no known type (it comes from `checksum`, a function value: `makeChecksum` returns a closure, and Kava has no function type yet), and the i32[]'s item is i32: keep the closure's state in a record and pass it to named functions, as `type State = { n: i32 }` with `function step(inout state: State): i32`";
  same_text "a closure called by its holder's name" (refusal ~text:"random(10)" (Known.unknown Unnamed (Closure_used { holder = Named "random"; maker = "makeRandom" })) "`drawn`" (Whole I32))
    "`random(10)` has no known type (it comes from `random`, a function value: `makeRandom` returns a closure, and Kava has no function type yet), and `drawn` is i32: keep the closure's state in a record and pass it to named functions, as `type State = { n: i32 }` with `function step(inout state: State): i32`";
  same_text "a call of an untyped function, its subject unnamed" (refusal ~text:"load()" (Known.unknown Unnamed (Call_untyped "load")) "`rows`" Number)
    "`load()` has no known type (it is a call of `load`, which has no result type), and `rows` is number: give `load` the result type `number`, declared by name: `function load(...): number`";
  let new_map : Ast.expression = New (name "Map", [], written_at 0) in
  same_text "a Map made with no type" (refusal ~text:"m" (Known.unknown (Written new_map) (Made_untyped Made_map)) "`made`'s result" (Map_of (Text, Whole I32)))
    "`m` has no known type (`new Map()` is a Map made with no declared type), and `made`'s result is Map<string, i32>: declare it with its type where it is made: `const m: Map<string, i32> = new Map()`";
  same_text "an untyped parameter" (refusal ~text:"n" (Known.unknown (Named "n") Untyped_parameter) "`post`'s parameter `amount`" (Whole I32))
    "`n` has no known type (it is a parameter with no type), and `post`'s parameter `amount` is i32: type the parameter `n` as `i32`";
  same_text "a local that starts as a literal" (refusal ~text:"i" (Known.unknown (Named "i") Starts_as_literal) "`n`" (Whole I32))
    "`i` has no known type (it starts as an integer literal, which gives it no type), and `n` is i32: type `i` where it is declared: `let i: i32 = ...`";
  let item = index (name "items") (name "i") in
  same_text "an item read at an untyped index" (refusal ~text:(spelled (binary Multiply item (name "k"))) (Known.unknown (Written item) (Index_unknown (name "i"))) "the number[]'s item" Number)
    "`items[i] * k` has no known type (`items[i]` is an item read at `i`, which has no known type), and the number[]'s item is number: an index is a whole number, and a read outside the array traps: type the index `i32` where it is declared, or convert it: `toI32(...)`";
  let quoted_item = index (name "xs") (Text "0") in
  same_text "an item read at a string" (refusal ~text:(spelled quoted_item) (Known.unknown (Written quoted_item) (Index_not_integer (Text "0", Text))) "`v`" (Whole I64))
    "`xs[\"0\"]` has no known type (it is an item read at `\"0\"`, which is string, not an integer), and `v` is i64: an index is a whole number, and a read outside the array traps: type the index `i32` where it is declared, or convert it: `toI32(...)`";
  let first_item = index (name "xs") (integer 0.0) in
  same_text "an item of an untyped array" (refusal ~text:(spelled first_item) (Known.unknown (Written first_item) (Item_of_untyped_array (name "xs"))) "`n`" Number)
    "`xs[0]` has no known type (it is an item read of an array with no known type), and `n` is number: type `xs` where it is declared, `const xs: number[] = ...`, and loop `for (const item of xs)`, where each item has its type";
  let field = member (index (name "ledgers") (integer 0.0)) "sum" in
  same_text "a field of an untyped array's item" (refusal ~text:(spelled field) (Known.unknown (Written field) (Field_of_untyped_item (name "ledgers"))) "`{ sum: i32 }`'s field `sum`" (Whole I32))
    "`ledgers[0].sum` has no known type (it is a field of an item of `ledgers`, an array with no known type), and `{ sum: i32 }`'s field `sum` is i32: type `ledgers` where it is declared, as an array of its items' type: `const ledgers: <item type>[] = ...`";
  same_text "undefined fits no type" (refusal ~text:"undefined" (Known.unknown (Named "undefined") Fits_no_type) "`f`'s result" Number)
    "`undefined` has no known type (it fits no type), and `f`'s result is number: give `f`'s result a number value on every way there";
  same_text "integer literals alone" (refusal ~text:"v.length" (Known.unknown (Named "v") Integer_literals_alone) "`sized`'s result" (Whole I64))
    "`v.length` has no known type (`v` is an array of integer literals alone, which agree on no type), and `sized`'s result is i64: integer literals take their type from where they go: type the array where it is written: `const v: i64[] = [...]`, or `i32[]`";
  same_text "a reason with no fix of its own, for a number place: convert" (refusal ~text:"v_J + 1" (Known.unknown (Named "v_J") Declared_nowhere) "`v_K`" (Whole I32))
    "`v_J + 1` has no known type (`v_J` is declared nowhere), and `v_K` is i32: convert it to its type where it comes from: `toI32(...)` of a number, or annotate its source as `i32`";
  same_text "near miss: for an array place, annotate" (refusal ~text:"xs.concat(ys)" (Known.unknown Unnamed New_untyped_array) "`joined`'s result" (Array_of (Whole I64)))
    "`xs.concat(ys)` has no known type (it is a new array with no type), and `joined`'s result is i64[]: annotate where `xs.concat(ys)` comes from as `i64[]`";
  same_text "a string's method on an untyped receiver" (refusal ~text:"arr.indexOf(2)" (Known.unknown Unnamed (Unknown_receiver (name "arr"))) "`n`" (Whole I32))
    "`arr.indexOf(2)` has no known type (it is a method called on `arr`, which has no known type), and `n` is i32: type `arr` where it comes from, as the type it holds";
  same_text "a Map's entry taken apart" (refusal ~text:"total += people" (Known.unknown (Named "people") Entry_taken_apart) "`total`" (Whole I32))
    "`total += people` has no known type (`people` is a part of a typed Map's entry, taken apart past `[key, value]`), and `total` is i32: name the entry's two parts, `for (const [key, value] of m)`, and read the value's fields";
  same_text "a row taken apart in a loop's head" (refusal ~text:"from" (Known.unknown (Named "from") Loop_head_rows) "the Map<string, string>'s key" Text)
    "`from` has no known type (it is a part of a row written in the loop's head and taken apart, which has no type), and the Map<string, string>'s key is string: write the rows as records of a type before the loop, and read their fields: `const rows: { <field>: <type>, ... }[] = [...]; for (const row of rows)`";
  same_text "an item of an array written in a loop's head" (refusal ~text:"t + k" (Known.unknown (Named "k") Loop_head_item) "`t`" (Whole I64))
    "`t + k` has no known type (`k` is an item of an array written in the loop's head, which has no type), and `t` is i64: write the array as a typed const before the loop, and loop over it: `const items: i64[] = [...]; for (const k of items)`";
  same_text "an item of a value of no known type" (refusal ~text:"c" (Known.unknown (Named "c") Unknown_item) "`isVowel`'s parameter `c`" Text)
    "`c` has no known type (it is an item of a value with no known type), and `isVowel`'s parameter `c` is string: type the array or the Map the loop walks where it is declared: `const items: string[] = ...`, or `Map<K, V>`";
  same_text "an object written with no type, for a string place" (refusal ~text:"people[stats.oldestAt].name" (Known.unknown (Named "stats") Untyped_object_literal) "`greet`'s parameter `name`" Text)
    "`people[stats.oldestAt].name` has no known type (`stats` is an object written with no type), and `greet`'s parameter `name` is string: give `stats` a record type where it is written: `const stats: { <field>: <type>, ... } = { ... }`";
  same_text "near miss: for a record place, the place's own type" (refusal ~text:"s" (Known.unknown (Named "s") Untyped_object_literal) "the record it updates" (Record [ ("a", Number) ]))
    "`s` has no known type (it is an object written with no type), and the record it updates is { a: number }: give `s` its record type where it is written: `const s: { a: number } = { ... }`";
  same_text "an instance whose types aren't proved" (refusal ~text:"new Set(xs)" (Known.unknown Unnamed Unproved_instance) "`seen`" (Set_of (Whole I64)))
    "`new Set(xs)` has no known type (it is an instance, whose types aren't proved yet), and `seen` is Set<i64>: annotate where `new Set(xs)` comes from as `Set<i64>`";
  same_text "an array literal with no type, named apart" (refusal ~text:"a" (Known.unknown (Named "a") Untyped_array_literal) "`first`'s parameter `xs`" (Array_of (Whole I64)))
    "`a` has no known type (it is an array written with no type), and `first`'s parameter `xs` is i64[]: annotate where `a` comes from as `i64[]`";
  same_text "a pattern's write of a typed local" (Typing_texts.pattern_write_refusal "a" (Whole I64))
    "`a` is i64, and a pattern gives it a value with no known type: write `a` by itself, `a = ...`, where its value is held to its type, or bind the pattern's values to new names";
  let place_texts =
    Known.
      [ Function_result "`u`"; Untyped_parameters "keep"; Thrown; Enclosing_array; Enclosing_object; Untyped_code "Box.put"; Untyped_method "call";
        Local_method ("set", "m"); Property_target (To_member (name "w", "a")); Accumulated; Function_value "compare";
        Joined { other = Array_lit ([], written_at 0); operator = "?:"; fix = Type_the_place }; Joined { other = name "ns"; operator = "??"; fix = Other_type (Array_of (Whole I64)) } ]
  in
  same_text "the untyped places, as the corpus's refusals say them" (String.concat "|" (List.map Typing_texts.untyped_place_text place_texts))
    (String.concat "|"
       [ "`u` has no result type"; "`keep`'s parameters have no type"; "a `throw` hands it to an untyped `catch`"; "the array it goes in has no type";
         "the object it goes in has no type"; "`Box.put` is untyped code"; "`call` is a method of a value with no known type"; "`set` is a method of `m`, which has no type";
         "`w.a` is a property of a value with no known type"; "it would be `reduce`'s accumulator, an untyped parameter";
         "`compare` is a function value, which Kava can't type yet"; "it meets `[...]` at `?:` with no type in common"; "it meets `ns` at `??` with no type in common" ]);
  same_text "an item target's text" (Typing_texts.untyped_place_text (Item_target (To_index (name "xs", binary Add (name "i") (integer 1.0)))))
    "`xs[i + 1]` is an item of a value with no known type";
  same_text "the given values a reason names" (Typing_texts.reason (Given_both (Described_shape (Whole I32), Described_literal)) ^ "; " ^ Typing_texts.reason (Given_both (Described_unassigned, Described_untyped)))
    "is given both i32 and an integer literal; is given both nothing and a value with no known type";
  same_text "a builtin's arithmetic, its root named" (Typing_texts.reason (Builtin_arithmetic (Some "s")))
    "is JavaScript's own arithmetic on a builtin's answer, and `s` is typed only by the value it starts with";
  same_text "near miss: no root, no clause" (Typing_texts.reason (Builtin_arithmetic None)) "is JavaScript's own arithmetic on a builtin's answer";
  same_text "a Map's iterator" (Typing_texts.reason (Map_iterator (Map_of (Text, Whole I32), call (member (name "m") "keys") [])))
    "is an iterator of a Map<string, i32>: walk it in place, `for (const k of m.keys())`";
  same_text "the power allow-list" Typing_texts.power_allowed
    "`**` takes two i32s or two i64s (an integer literal takes the other side's type); any other power needs a function of your own, with no operator";
  same_text "an operator's verb and compound" (Typing_texts.operator_verb Remainder ^ "|" ^ Typing_texts.operator_verb Less ^ "|" ^ Typing_texts.operator_verb Shift_left ^ "|" ^ Typing_texts.compound_text Shift_right_unsigned)
    "takes the remainder of|compares|combines|>>>="

let () =
  List.iter (fun (name, count) -> Printf.printf "%s: %d cases\n" name !count) (List.rev !module_counts);
  Printf.printf "TYPING LEAVES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
