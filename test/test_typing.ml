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
  let signature : Typing_facts.signature = { name = Some "f"; position = written_at 0; parameters = []; result = Void } in
  let signed = Typing_facts.signature_added facts 2 signature in
  refuses "a function's signature twice is refused" (fun () -> Typing_facts.signature_added signed 2 signature);
  check "near miss: a named function expression's wrapper and its inner function share a position, not a number"
    (Typing_facts.Function_map.cardinal (Typing_facts.signature_added signed 3 signature).signatures = 2);
  let literal = Typing_facts.literal_added facts (written_at 6) (Whole I64) in
  check "a literal's type again is no change (a literal walked twice)"
    (Typing_facts.Position_map.cardinal (Typing_facts.literal_added literal (written_at 6) (Whole I64)).literal_shapes = 1);
  refuses "near miss: a literal given another type is refused" (fun () -> Typing_facts.literal_added literal (written_at 6) Number);
  let fielded = Typing_facts.declared_field_met (Typing_facts.declared_field_met facts (written_at 10)) (written_at 20) in
  check "the first declared field met is kept" (Option.map (fun (p : Lexer.source_position) -> p.offset) fielded.first_declared_field = Some 10);
  let anchor : Trap.anchor = { span = { start = 0; stop = 5 }; operator = written_at 2 } in
  let trap operation offset : Trap.t = { position = written_at offset; operation; anchor } in
  check "two traps at one offset of one operation are one"
    (Trap.is_same_trap (trap (Integer_trap (Overflow, I32)) 2) { (trap (Integer_trap (Overflow, I32)) 2) with anchor = { anchor with span = { start = 1; stop = 5 } } });
  check "near miss: one operation on another integer type is another trap"
    (not (Trap.is_same_trap (trap (Integer_trap (Overflow, I32)) 2) (trap (Integer_trap (Overflow, I64)) 2)));
  check "near miss: `toNumber`'s kept value and toI64's are two traps" (not (Trap.is_same_trap (trap (Kept Kept_number) 2) (trap (Kept (Kept_integer I64)) 2)));
  check "the compound assignments that trap" (List.filter_map Trap.compound_assignment [ Add; Subtract; Multiply; Remainder ] = [ Add_assign; Subtract_assign; Multiply_assign; Remainder_assign ]);
  check "near miss: a division, a power, a shift and a comparison make none" (List.filter_map Trap.compound_assignment [ Divide; Power; Shift_left; Less ] = []);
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
  let number value spelling : Ast.expression = Number (value, spelling, written_at 0) in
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
  check "a class named `number` is a class, not the type `number`"
    (not (Kava_types.equal (Instance "number") Number) && not (Typing_shapes.is_fit (Declared (Instance "number")) Number) && not (Typing_shapes.is_numeric (Instance "number")));
  check "near miss: arrays of each differ too, though they spell alike" (Kava_types.spelling (Array_of (Instance "number")) = "number[]" && not (Kava_types.equal (Array_of (Instance "number")) (Array_of Number)));
  check "near miss: a class is its own type" (Kava_types.equal (Array_of (Instance "number")) (Array_of (Instance "number")));
  check "a function's evidence is a function" (Typing_shapes.evidence (Known.unknown Unnamed Is_function) = A_function);
  check "near miss: a class is unproved" (Typing_shapes.evidence (Known.unknown Unnamed Is_class) = Unproved);
  check "an operand's provenance" (Typing_shapes.operand (Declared Text) = Typed_operand (Text, Declared_type) && Typing_shapes.operand (Plain Text) = Typed_operand (Text, Inferred_type));
  check "split answers a fresh string array" (Typing_shapes.text_method_answer "split" = Some (Array_of Text));
  check "near miss: `at` has no listed answer" (Typing_shapes.text_method_answer "at" = None);
  let parameter name shape is_rest : Typing_shapes.parameter_types = { name; shape; is_rest } in
  let rest_signature : Typing_shapes.function_types =
    { name = Some "f"; parameters = [ parameter "a" (Some Text) false; parameter "xs" (Some (Array_of (Whole I32))) true ]; result = Void_result }
  in
  let xs_item = Some (parameter "xs" (Some (Whole I32)) true) and a_own = Some (parameter "a" (Some Text) false) in
  check "a rest fills every argument from its place on, as its item's type; before it, each its own"
    (Typing_shapes.filled_parameters rest_signature 4 = [ a_own; xs_item; xs_item; xs_item ]);
  let plain_signature = { rest_signature with parameters = [ parameter "a" (Some Text) false ] } in
  check "near miss: with no rest, past the last there is none" (Typing_shapes.filled_parameters plain_signature 2 = [ a_own; None ]);
  check "no arguments fill nothing" (Typing_shapes.filled_parameters rest_signature 0 = []);
  let many count : Typing_shapes.function_types = { name = None; parameters = List.init count (fun i -> parameter (string_of_int i) (Some Number) false); result = Void_result } in
  let words count =
    let signature = many count in
    let before = Gc.minor_words () in
    ignore (Typing_shapes.filled_parameters signature count);
    Gc.minor_words () -. before
  in
  let ratio = words 8000 /. words 2000 in
  check (Printf.sprintf "the parameters of 2000 against 8000 arguments are filled linearly: words ratio %.2f (bound 5.0)" ratio) (ratio <= 5.0);
  let signature result parameters : Typing_shapes.function_types option = Some { name = None; parameters; result } in
  let taking shape = parameter "x" (Some shape) false in
  check "two signatures of one types are one, their parameters' names aside"
    (Typing_shapes.is_same_signature (signature (Typed_result Number) [ taking (Whole I32) ]) (signature (Typed_result Number) [ { (taking (Whole I32)) with name = "y" } ]));
  check "near miss: a rest is not an array parameter"
    (not (Typing_shapes.is_same_signature (signature (Typed_result Number) [ taking (Array_of (Whole I32)) ]) (signature (Typed_result Number) [ { (taking (Array_of (Whole I32))) with is_rest = true } ])));
  check "near miss: void is not untyped, and none is not one" (not (Typing_shapes.is_same_signature (signature Void_result []) (signature Untyped_result [])) && not (Typing_shapes.is_same_signature None (signature Void_result [])) && Typing_shapes.is_same_signature None None);
  check "records in another order are one type in a signature"
    (Typing_shapes.is_same_signature (signature (Typed_result (Record [ ("a", Text); ("b", Number) ])) []) (signature (Typed_result (Record [ ("b", Number); ("a", Text) ])) []));
  check "kava's conversions are reserved, `indexOfFrom` last" (List.nth Typing_shapes.reserved_names 7 = "indexOfFrom" && List.length Typing_shapes.reserved_names = 8)

(* ---- Typing_texts: each refusal text is a corpus strip refusal's, copied
   from oracles/middle/programs (the `kava: type: ` before it and the
   `(line, column)` after it left out), which the Roc wrote ---- *)

let no_span : Ast.span = { start_offset = 0; end_offset = 0 }
let call callee arguments : Ast.expression = Call { callee; arguments = List.map (fun argument -> Ast.Single argument) arguments; position = written_at 0; span = no_span }
let member receiver key : Ast.expression = Member { receiver; key; position = written_at 0; span = no_span }
let index receiver key : Ast.expression = Index { receiver; key; position = written_at 0; span = no_span }
let binary operator left right : Ast.expression = Binary { operator; left; right; position = written_at 0; span = no_span }
let integer value : Ast.expression = Number (value, Integer, written_at 0)

(* The refusal of [known] held to [place], [shape], its text the
   expression's spelling. *)
let refusal ?(is_division = false) ~text known place shape =
  match Typing_texts.fit_refusal known { text; is_division; place; shape; is_key_place = false } with Some why -> why | None -> "fits"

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
    "`n` is i64, and `x` is number: an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code: write `toNumber(n)`";
  same_text "an array for an array of another item: exact" (refusal ~text:"a" (Declared (Array_of (Whole I32))) "`b`" (Array_of Number))
    "`a` is i32[], and `b` is number[]: an array changes in place, so its item type is exact: type `b` as `i32[]`";
  same_text "near miss: a declared i32 fits an i64 place" (refusal ~text:"a" (Declared (Whole I32)) "`b`" (Whole I64)) "fits";
  same_text "a builtin, named as written" (refusal ~text:"Number" (Known.unknown (Named "Number") Builtin) "`m`" Number)
    "`Number` has no known type (it is a builtin), and `m` is number: `Number` is a builtin kava gives no type: write a number value in its place";
  let array_call = call (name "Array") [ integer 3.0 ] in
  same_text "a global with no known answer" (refusal ~text:(spelled array_call) (Known.unknown (Written array_call) (Unanswered "Array")) "`xs`" (Array_of (Whole I64)))
    "`Array(3)` has no known type (it has no known type: `Array` has no known answer), and `xs` is i64[]: make it filled, with its item type: `new Array<i64>(n).fill(v)`";
  let sqrt_call = call (member (name "Math") "sqrt") [ name "n" ] in
  same_text "Math on an i64, for a number place" (refusal ~text:(spelled sqrt_call) (Known.unknown (Written sqrt_call) (Math_on_i64 "sqrt")) "`r`" Number)
    "`Math.sqrt(n)` has no known type (it is `Math.sqrt` on an i64, and an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code), and `r` is number: convert it to its type where it comes from: `toNumber(...)` of a number, or annotate its source as `number`";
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
      [ Function_result (Named_function "u"); Untyped_parameters "keep"; Thrown; Enclosing_array; Enclosing_object; Untyped_code "Box.put"; Untyped_method "call";
        Local_method ("set", "m"); Property_target (To_member (name "w", "a")); Accumulated; Function_value "compare";
        Joined { other = Array_lit ([], written_at 0); operator = Conditional_join; fix = Type_the_place }; Joined { other = name "ns"; operator = Nullish_join; fix = Other_type (Array_of (Whole I64)) } ]
  in
  same_text "the untyped places, as the corpus's refusals say them" (String.concat "|" (List.map Typing_texts.untyped_place_text place_texts))
    (String.concat "|"
       [ "`u` has no result type"; "`keep`'s parameters have no type"; "a `throw` hands it to an untyped `catch`"; "the array it goes in has no type";
         "the object it goes in has no type"; "`Box.put` is untyped code"; "`call` is a method of a value with no known type"; "`set` is a method of `m`, which has no type";
         "`w.a` is a property of a value with no known type"; "it would be `reduce`'s accumulator, an untyped parameter";
         "`compare` is a function value, which Kava can't type yet"; "it meets `[...]` at `?:` with no type in common"; "it meets `ns` at `??` with no type in common" ]);
  same_text "a function as a message names it" (String.concat "|" (List.map Typing_texts.function_name_text Known.[ Named_function "f"; Comparator; Anonymous ]))
    "`f`|the comparator|the function";
  same_text "the join operators" (String.concat " " (List.map Typing_texts.join_operator_text Known.[ And_join; Or_join; Nullish_join; Conditional_join ])) "&& || ?? ?:";
  same_text "an item target's text" (Typing_texts.untyped_place_text (Item_target (To_index { receiver = name "xs"; key = binary Add (name "i") (integer 1.0); position = written_at 0; span = { start_offset = 0; end_offset = 0 } })))
    "`xs[i + 1]` is an item of a value with no known type";
  same_text "the given values a reason names" (Typing_texts.reason (Given_both (Described_shape (Whole I32), Described_literal)) ^ "; " ^ Typing_texts.reason (Given_both (Described_unassigned, Described_untyped)))
    "is given both i32 and an integer literal; is given both nothing and a value with no known type";
  same_text "a builtin's arithmetic, its root named" (Typing_texts.reason (Builtin_arithmetic (Some "s")))
    "is JavaScript's own arithmetic on a builtin's answer, and `s` is typed only by the value it starts with";
  same_text "near miss: no root, no clause" (Typing_texts.reason (Builtin_arithmetic None)) "is JavaScript's own arithmetic on a builtin's answer";
  same_text "a Map's iterator" (Typing_texts.reason (Map_iterator (Map_of (Text, Whole I32), call (member (name "m") "keys") [])))
    "is an iterator of a Map<string, i32>: walk it in place, `for (const k of m.keys())`";
  same_text "the power allow-list" Typing_texts.power_allowed
    "`**` takes two i32s or two i64s (an integer literal takes the other side's type); a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator";
  same_text "an operator's verb and compound" (Typing_texts.operator_verb Remainder ^ "|" ^ Typing_texts.operator_verb Less ^ "|" ^ Typing_texts.operator_verb Shift_left ^ "|" ^ Typing_texts.compound_text Shift_right_unsigned)
    "takes the remainder of|compares|combines|>>>="

(* ---- Class_table: KavaClasses.roc's test block, then the table a program
   gives ---- *)

let owned text = match Kava_program.owned ~file:"t.kava" text with Ok owned -> owned | Error refusal -> failwith ("refused: " ^ refusal.why)

(* The class checks' outcome on [text]: `ok`, or the refusal as kava prints it. *)
let class_outcome text =
  match Kava_program.owned ~file:"t.kava" text with
  | Error refusal -> "before typing: " ^ refusal.why
  | Ok owned -> (
    match Class_checks.checked_classes owned.reader owned.tree with
    | Ok _ -> "ok"
    | Error refusal -> Printf.sprintf "kava: %s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)

let classes_read text =
  let owned = owned text in
  match Class_checks.checked_classes owned.reader owned.tree with Ok classes -> classes | Error refusal -> failwith ("refused: " ^ refusal.why)

let () =
  section "class_table";
  (* KavaClasses.roc:296-314, "A class extends its parent's parent too, and
     no class extends a stranger". *)
  let class_named class_name parent_name : Class_table.class_facts =
    { class_name; parent_name; fields = []; methods = []; constructor_position = written_at 0; is_typed = true }
  in
  let classes = Class_table.indexed [ class_named "A" None; class_named "B" (Some "A"); class_named "C" (Some "B"); class_named "D" None ] in
  check "a class extends its parent's parent too, and no class extends a stranger"
    (Class_table.descends classes ~child:"C" ~ancestor:"A" && not (Class_table.descends classes ~child:"D" ~ancestor:"A"));
  refuses "two classes of one name are refused" (fun () -> Class_table.indexed [ class_named "A" None; class_named "A" None ]);
  let program =
    "class A {\n  n: i32 = 1;\n  get(): i32 {\n    return this.n;\n  }\n}\nclass B extends A {\n  put(x: i32): void {\n    this.n = x;\n  }\n}\nclass U {\n  m() {\n    return 1;\n  }\n}\nfunction f() {\n  class Inner {}\n  return new Inner();\n}\nconsole.log(new B().get(), new U().m(), f());\n"
  in
  let classes = classes_read program in
  same_text "the top-level classes, in written order, each typed or not; a class inside a function is none of them"
    (String.concat "; "
       (List.map
          (fun (facts : Class_table.class_facts) ->
            Printf.sprintf "%s<%s typed=%b methods=%s" facts.class_name (Option.value facts.parent_name ~default:"-") facts.is_typed
              (String.concat "," (List.map (fun (place : Class_table.method_place) -> Printf.sprintf "%s@%d:%d" place.method_name place.position.line place.position.column) facts.methods)))
          (Class_table.classes_in_order classes)))
    "A<- typed=true methods=get@3:3; B<A typed=true methods=put@8:3; U<- typed=false methods=m@13:3";
  check "a field is found through the parent" (Class_table.field_type classes ~class_name:"B" "n" = Some (Whole I32));
  check "near miss: a parent has no child's member" (Class_table.inherited_method classes ~class_name:"A" "put" = None);
  check "a typed class's members are typed members" (Class_table.has_typed_member classes "put" && Class_table.has_typed_member classes "n");
  check "near miss: an untyped class's are not" (not (Class_table.has_typed_member classes "m"));
  let lineage = classes_read "class A {}\nclass B extends A {}\nclass C extends B {\n  f(x: i32): i32 {\n    return x;\n  }\n}\nclass D {}\nconsole.log(new C().f(1), new D());\n" in
  same_text "a typed child types its whole lineage, and no stranger"
    (String.concat " " (List.map (fun (facts : Class_table.class_facts) -> Printf.sprintf "%s=%b" facts.class_name facts.is_typed) (Class_table.classes_in_order lineage)))
    "A=true B=true C=true D=false";
  let chain length =
    "class C0 {\n  m0(): i32 {\n    return 0;\n  }\n}\n"
    ^ String.concat "" (List.init (length - 1) (fun i -> Printf.sprintf "class C%d extends C%d {\n  m%d(): i32 {\n    return %d;\n  }\n}\n" (i + 1) i (i + 1) (i + 1)))
    ^ "console.log(new C0().m0());\n"
  in
  let long = classes_read (chain 400) in
  check "a 400-class chain flattens: its last class reaches the first's method" (Class_table.inherited_method long ~class_name:"C399" "m0" <> None);
  (* The class checks over a chain, the tree read beforehand: their words
     grow with the chain, not with its square. *)
  let words length =
    let owned = owned (chain length) in
    let before = Gc.minor_words () in
    ignore (Class_checks.checked_classes owned.reader owned.tree);
    Gc.minor_words () -. before
  in
  let ratio = words 2000 /. words 500 in
  check (Printf.sprintf "the class checks of a 500- against a 2000-class chain are linear: words ratio %.2f (bound 5.0)" ratio) (ratio <= 5.0)

(* ---- Class_checks: the corpus's refusals, each beside a near miss ---- *)

let rec kava_files folder =
  Array.fold_left
    (fun found name ->
      let path = Filename.concat folder name in
      if Sys.is_directory path then List.rev_append (kava_files path) found else if Filename.check_suffix name ".kava" then path :: found else found)
    [] (Sys.readdir folder)

let read_file path = In_channel.with_open_bin path In_channel.input_all

(* Whether [text] holds [word]. *)
let contains text word =
  let length = String.length word in
  let rec from start = start + length <= String.length text && (String.sub text start length = word || from (start + 1)) in
  from 0

let () =
  section "class_checks";
  same_text "a type naming no class" (class_outcome "function f(p: Nope): i32 {\n  return 1;\n}\nconsole.log(f(null));\n")
    "kava: type: `Nope` names no class of this program: declare `class Nope`, or name a class it declares (line 1, column 1)";
  same_text "near miss: a class declared later is named" (class_outcome "function f(p: P): i32 {\n  return 1;\n}\nclass P {}\nconsole.log(f(new P()));\n") "ok";
  same_text "TypeScript's `any`" (class_outcome "let x: any = 1;\nconsole.log(x);\n")
    "kava: type: `any` is TypeScript's, and KavaScript has no such type: write the value's own type, a scalar (`number`, `i64`, `string`, ...), an array, a record or a class (line 1, column 5)";
  same_text "`void` as a value's type" (class_outcome "let x: void[] = [];\nconsole.log(x);\n")
    "kava: type: `void` is only a function's result, written `): void`; a value has a type: name it (line 1, column 5)";
  same_text "a class inside a record's field and an array"
    (class_outcome "class P {}\nlet r: { ps: Q[] } = { ps: [] };\nconsole.log(r, new P());\n")
    "kava: type: `Q` names no class of this program: declare `class Q`, or name a class it declares (line 2, column 5)";
  same_text "a field with no value" (class_outcome "class C {\n  n: number;\n}\nconsole.log(new C());\n")
    "kava: type: `C`'s field `n` has no value: write `n: number = <a literal>;` (line 2, column 3)";
  same_text "a field given no literal" (class_outcome "class C {\n  n: number = 1 + 2;\n}\nconsole.log(new C());\n")
    "kava: type: `C`'s field `n` is given `1 + 2`, and a declared field's value is a literal of its type: write `n: number = <a literal>;` and set `this.n = 1 + 2` in the constructor (line 2, column 3)";
  same_text "an i32 field spelled `2.0`" (class_outcome "class C {\n  n: i32 = -2.0;\n}\nconsole.log(new C());\n")
    "kava: type: `-2.0` is spelled with a decimal point or an exponent, and an i32 takes an integer literal: write `-2` (line 2, column 3)";
  same_text "near miss: literals of each type pass"
    (class_outcome "class C {\n  a: i32 = -2;\n  b: i64 = 9007199254740991;\n  c: number = -0.5;\n  d: string = \"s\";\n  e: boolean = false;\n  f: i32[] = [];\n}\nconsole.log(new C());\n")
    "ok";
  same_text "an i32 field past i32's range" (class_outcome "class C {\n  n: i32 = 2147483648;\n}\nconsole.log(new C());\n")
    "kava: type: `C`'s field `n` is given `2147483648`, and a declared field's value is a literal of its type: write `n: i32 = <a literal>;` and set `this.n = 2147483648` in the constructor (line 2, column 3)";
  (* The Roc tested no range after a `-`, and accepted these; kava refuses them. *)
  let field_outcome written = class_outcome ("class C {\n  n: " ^ written ^ ";\n}\nconsole.log(new C());\n") in
  same_text "a negative i32 field past i32's range" (field_outcome "i32 = -3000000000")
    "kava: type: `C`'s field `n` is given `-3000000000`, and a declared field's value is a literal of its type: write `n: i32 = <a literal>;` and set `this.n = -3000000000` in the constructor (line 2, column 3)";
  same_text "near miss: i32's least value" (field_outcome "i32 = -2147483648") "ok";
  same_text "one past i32's least value" (field_outcome "i32 = -2147483649")
    "kava: type: `C`'s field `n` is given `-2147483649`, and a declared field's value is a literal of its type: write `n: i32 = <a literal>;` and set `this.n = -2147483649` in the constructor (line 2, column 3)";
  same_text "near miss: i32's greatest value" (field_outcome "i32 = 2147483647") "ok";
  same_text "near miss: i64's least and greatest values" (field_outcome "i64 = -9007199254740991" ^ " " ^ field_outcome "i64 = 9007199254740991") "ok ok";
  same_text "one past i64's least value" (field_outcome "i64 = -9007199254740992")
    "kava: type: `C`'s field `n` is given `-9007199254740992`, and a declared field's value is a literal of its type: write `n: i64 = <a literal>;` and set `this.n = -9007199254740992` in the constructor (line 2, column 3)";
  same_text "one past i64's greatest value" (field_outcome "i64 = 9007199254740992")
    "kava: type: `C`'s field `n` is given `9007199254740992`, and a declared field's value is a literal of its type: write `n: i64 = <a literal>;` and set `this.n = 9007199254740992` in the constructor (line 2, column 3)";
  same_text "a field redeclared at another type"
    (class_outcome "class A {\n  n: i32 = 1;\n}\nclass B extends A {\n  n: number = 1;\n}\nconsole.log(new B());\n")
    "kava: type: `B.n` is `number`, and the field it redeclares is `i32`: a subclass's member keeps its parent's types (line 5, column 3)";
  same_text "near miss: redeclared at its type"
    (class_outcome "class A {\n  n: i32 = 1;\n}\nclass B extends A {\n  n: i32 = 2;\n}\nconsole.log(new B());\n")
    "ok";
  same_text "a method overriding with another result"
    (class_outcome "class A {\n  get(): i32 {\n    return 1;\n  }\n}\nclass B extends A {\n  get(): number {\n    return 1;\n  }\n}\nconsole.log(new B().get());\n")
    "kava: type: `B.get` is `get(): number`, and the method it overrides is `get(): i32`: a subclass's member keeps its parent's types (line 7, column 3)";
  same_text "an untyped override of a typed method"
    (class_outcome "class A {\n  get(): i32 {\n    return 1;\n  }\n}\nclass B extends A {\n  get() {\n    return 1;\n  }\n}\nconsole.log(new B().get());\n")
    "kava: type: `B.get` is untyped, and the method it overrides is `get(): i32`: a subclass's member keeps its parent's types (line 7, column 3)";
  same_text "near miss: an override with its parent's types, a parameter renamed"
    (class_outcome "class A {\n  put(x: i32): void {}\n}\nclass B extends A {\n  put(y: i32): void {}\n}\nnew B().put(1);\n")
    "ok";
  same_text "a rest parameter for an array parameter"
    (class_outcome "class A {\n  f(xs: i32[]): i32 {\n    return 1;\n  }\n}\nclass B extends A {\n  f(...xs: i32[]): i32 {\n    return 2;\n  }\n}\nconsole.log(new B().f(1));\n")
    "kava: type: `B.f` is `f(...xs: i32[]): i32`, and the method it overrides is `f(xs: i32[]): i32`: a subclass's member keeps its parent's types (line 7, column 3)";
  same_text "a field shadowing a method"
    (class_outcome "class A {\n  n(): i32 {\n    return 1;\n  }\n}\nclass B extends A {\n  n: i32 = 1;\n}\nconsole.log(new B());\n")
    "kava: type: `B.n` is a field, and `n` above it a method: a subclass's member keeps its parent's types: rename one (line 7, column 3)";
  same_text "a method shadowing a field"
    (class_outcome "class A {\n  n: i32 = 1;\n}\nclass B extends A {\n  n(): i32 {\n    return 1;\n  }\n}\nconsole.log(new B().n());\n")
    "kava: type: `B.n` is a method, and `n` above it a field: a subclass's member keeps its parent's types: rename one (line 5, column 3)";
  (* The front end refuses a subclass before its parent and two classes of
     one name, so Class_table sees neither: a parent always comes first,
     and Class_table.indexed's assertion holds. *)
  let parse_refused = "before typing: the program without its additions is not in the JavaScript subset: unsupported: " in
  same_text "a subclass before its parent is the front end's refusal" (class_outcome "class B extends A {}\nclass A {}\nconsole.log(new B());\n")
    (parse_refused ^ "`extends` of anything but a class declared above");
  same_text "near miss: its parent first" (class_outcome "class A {}\nclass B extends A {}\nconsole.log(new B());\n") "ok";
  same_text "two top-level classes of one name are the front end's refusal" (class_outcome "class A {}\nclass A {}\nconsole.log(new A());\n")
    (parse_refused ^ "two classes named `A`");
  same_text "near miss: two names" (class_outcome "class A {}\nclass B {}\nconsole.log(new A(), new B());\n") "ok";
  (* The corpus: every program whose class checks refuse is refused by the
     Roc with the same text, at the same place. *)
  let compared = ref 0 and differing = ref [] in
  List.iter
    (fun path ->
      match Kava_program.owned ~file:path (read_file path) with
      | Error _ -> ()
      | Ok owned -> (
        match Class_checks.checked_classes owned.reader owned.tree with
        | Ok _ ->
          (* A Roc refusal of the class checks' own words is a miss. *)
          let roc = match read_file (path ^ ".strip.refusal") with text -> String.trim text | exception Sys_error _ -> "" in
          let words =
            [ "names no class of this program"; "is TypeScript's, and KavaScript has no such type"; "`void` is only a function's result";
              "` has no value: write `"; "a declared field's value is a literal of its type"; "a subclass's member keeps its parent's types" ]
          in
          if List.exists (fun word -> contains roc word) words then differing := (path ^ ": passed / Roc: " ^ roc) :: !differing
        | Error refusal ->
          incr compared;
          let printed = Printf.sprintf "kava: %s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column in
          let roc = match read_file (path ^ ".strip.refusal") with text -> String.trim text | exception Sys_error _ -> "(accepted)" in
          if roc <> printed then differing := (path ^ ": " ^ printed ^ " / Roc: " ^ roc) :: !differing))
    (kava_files "../oracles/middle/programs");
  Printf.printf "class checks: %d corpus refusals compared to the Roc's\n" !compared;
  check
    (Printf.sprintf "every corpus refusal of the class checks is the Roc's (%d compared; first differing: %s)" !compared
       (match List.rev !differing with first :: _ -> first | [] -> "none"))
    (!compared >= 10 && !differing = [])

let () =
  List.iter (fun (name, count) -> Printf.printf "%s: %d cases\n" name !count) (List.rev !module_counts);
  Printf.printf "TYPING LEAVES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
