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

let () =
  List.iter (fun (name, count) -> Printf.printf "%s: %d cases\n" name !count) (List.rev !module_counts);
  Printf.printf "TYPING LEAVES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
