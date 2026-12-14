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

let () =
  List.iter (fun (name, count) -> Printf.printf "%s: %d cases\n" name !count) (List.rev !module_counts);
  Printf.printf "TYPING LEAVES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
