(* The one home of typing's message text. Roc oracle: KavaTypingReasons,
   and KavaTypingSyntax's texts. *)

open Known

let name = Typing_shapes.written_name

let subject_text = function Unnamed -> "" | Named text -> text | Written code -> Expression_text.spelling code

let described_text = function
  | Described_shape shape -> name shape
  | Described_literal -> "an integer literal"
  | Described_unassigned -> "nothing"
  | Described_untyped -> "a value with no known type"

let known_text known = described_text (Known.described known)

let function_type_missing = "Kava has no function type yet"

let function_value_why = "a function value, and " ^ function_type_missing

let passed_function_why = "a function passed as a value, and " ^ function_type_missing

let closure_fix =
  "keep the closure's state in a record and pass it to named functions, as "
  ^ "`type State = { n: i32 }` with `function step(inout state: State): i32`"

let typed_root_fix root = "type `" ^ root ^ "` where it is declared: `let " ^ root ^ ": <its type> = ...`"

let passed_function_fix = "call the function it stands for by its own name"

(* Why an i64 meets a number only through `toNumber` (Steve, 12-17): an
   i64 is held to ±(2^53 - 1), so the conversion is exact, and it is
   written out so the change of arithmetic shows. Roc-held oracles print
   the Roc's older words; checks/beyond_roc.ml's [reworded] holds them. *)
let i64_to_number_why = "an i64 becomes a number only by `toNumber`, so the switch to floating-point arithmetic shows in the code"

(* Why an i64 doesn't meet a number, after what `is` it. *)
let rounded_i64_text what = "is " ^ what ^ ", and " ^ i64_to_number_why

let reason = function
  | Fits_no_type -> "fits no type"
  | Optional_chain -> "is an optional chain"
  | Is_class -> "is a class"
  | Is_function -> "is a function"
  | Is_instance -> "is an instance"
  | Unproved_instance -> "is an instance, whose types aren't proved yet"
  | Destructuring -> "is a destructuring"
  | Given_by_pattern -> "is given a value by a pattern"
  | Bound_by_pattern -> "is bound by a pattern"
  | Taken_apart -> "is a part of a typed value, taken apart"
  | Caught -> "is what a `catch` caught"
  | Class_part -> "is a class's own part"
  | Spread -> "is a spread"
  | Refused -> "is refused"
  | Untyped_property -> "is a property, whose type isn't known"
  | Untyped_array_literal -> "is an array written with no type"
  | Integer_literals_alone -> "is an array of integer literals alone, which agree on no type"
  | Untyped_object_literal -> "is an object written with no type"
  | Builtin -> "is a builtin"
  | Declared_nowhere -> "is declared nowhere"
  | Read_early -> "is read before it is declared"
  | Untyped_parameter -> "is a parameter with no type"
  | Starts_as_literal -> "starts as an integer literal, which gives it no type"
  | Declared_valueless -> "is declared with no value"
  | Sides_differ -> "is one of two values that differ"
  | Loose_arithmetic -> "is JavaScript's own arithmetic on values of no one type"
  | Mixes_types -> "mixes two types"
  | Own_bitwise -> "is JavaScript's own bitwise arithmetic"
  | Own_arithmetic -> "is JavaScript's own arithmetic"
  | Builtin_arithmetic None -> "is JavaScript's own arithmetic on a builtin's answer"
  | Builtin_arithmetic (Some root) ->
    "is JavaScript's own arithmetic on a builtin's answer, " ^ "and `" ^ root ^ "` is typed only by the value it starts with"
  | Own_number_conversion -> "is JavaScript's own conversion to a number"
  | Typeless -> "has no known type"
  | Property_written -> "is a property's new value"
  | Item_written -> "is an item's new value"
  | Constructor_call -> "is a constructor's call"
  | Builtin_answer -> "has no known type: it is a builtin's answer"
  | May_be_undefined -> "may be `undefined`"
  | Is_undefined -> "is `undefined`"
  | New_untyped_array -> "is a new array with no type"
  | Callback_answer -> "is a callback's answer, with no type"
  | Math_on_non_number -> "is `Math` on a value that isn't a number"
  | Math_on_spread -> "is `Math` on a spread, whose values' types aren't known"
  | Math_mixed_i64 -> rounded_i64_text "`Math` on an i64 and a number"
  | Math_on_i64 method_name -> rounded_i64_text ("`Math." ^ method_name ^ "` on an i64")
  | Loop_head_item -> "is an item of an array written in the loop's head, " ^ "which has no type"
  | Unknown_item -> "is an item of a value with no known type"
  | Loop_head_rows -> "is a part of a row written in the loop's head and taken apart, " ^ "which has no type"
  | Entry_taken_apart -> "is a part of a typed Map's entry, taken apart past `[key, value]`"
  | Given_both (one, other) -> "is given both " ^ described_text one ^ " and " ^ described_text other
  | Made_untyped Made_map -> "is a Map made with no declared type"
  | Made_untyped Made_set -> "is a Set made with no declared type"
  | Made_untyped Made_array -> "is an array made with no item type"
  | Array_holes -> "has holes until it is filled"
  | Item_of_untyped_array _ -> "is an item read of an array with no known type"
  | Field_of_untyped_item array -> "is a field of an item of `" ^ Expression_text.spelling array ^ "`, " ^ "an array with no known type"
  | Index_not_integer (key, found) -> "is an item read at `" ^ Expression_text.spelling key ^ "`, which is " ^ name found ^ ", not an integer"
  | Index_unknown key -> "is an item read at `" ^ Expression_text.spelling key ^ "`, which has no known type"
  | Map_iterator (map, iterator) ->
    let walk = "walk it in place, `for (const k of " ^ Expression_text.spelling iterator ^ ")`" in
    "is an iterator of a " ^ name map ^ ": " ^ walk
  | Call_void { callee; is_said = true } -> "is a call of `" ^ callee ^ "`, whose result is `void`"
  | Call_void { callee; is_said = false } -> "is a call of `" ^ callee ^ "`, whose body returns no value"
  | Call_untyped callee -> "is a call of `" ^ callee ^ "`, which has no result type"
  | Named_untyped callee -> "has no known type: `" ^ callee ^ "` has no result type"
  | Untyped_callee -> "has no known type: what it calls has no result type"
  | Unanswered called -> "has no known type: `" ^ called ^ "` has no known answer"
  | Unlisted_method method_name -> "has no known type: `" ^ method_name ^ "` " ^ "isn't a builtin with a known answer"
  | Closure_made maker -> "is a closure `" ^ maker ^ "` returns: " ^ function_value_why
  | Closure_used { holder; maker } ->
    "comes from `" ^ subject_text holder ^ "`, a function value: `" ^ maker ^ "` returns a closure, and " ^ function_type_missing
  | Parameter_called parameter -> "is a call of `" ^ parameter ^ "`, " ^ passed_function_why
  | Unknown_receiver receiver -> "is a method called on `" ^ Expression_text.spelling receiver ^ "`, " ^ "which has no known type"

type fitting = { text : string; is_division : bool; place : string; shape : Kava_types.shape; is_key_place : bool }

let fraction_why = "a number may hold a fraction or NaN, so name the rounding"

(* A number's fix for an integer's place: the rounding named, and
   `divTrunc` when the value is a division. *)
let rounding_fix ~text ~is_division ~convert =
  let divided = if is_division then ", or `divTrunc(a, b)` for a division rounded toward zero" else "" in
  fraction_why ^ ": `" ^ convert ^ "(Math.floor(" ^ text ^ "))`" ^ divided

(* The conversion a number type's value needs for another's place. *)
let conversion_fix ~(found : Kava_types.shape) fitting ~convert =
  match (found, fitting.shape) with
  | Whole I64, Number -> i64_to_number_why ^ ": write `toNumber(" ^ fitting.text ^ ")`"
  | Number, Whole _ -> rounding_fix ~text:fitting.text ~is_division:fitting.is_division ~convert
  | Whole I64, Whole I32 -> "an i64 may be past an i32's range: write `toI32(" ^ fitting.text ^ ")`, which traps when it is"
  | _ -> "convert it: `" ^ convert ^ "(" ^ fitting.text ^ ")`"

(* The fix for a value of [found] at a Map's key or a Set's item, whose type
   can't become [found]: the value converted where a conversion is known,
   else keyed otherwise. *)
let key_fix ~(found : Kava_types.shape) fitting ~convert =
  match (fitting.shape, found) with
  | Text, (Number | Boolean | Big) -> "a Map's key or a Set's item can't be a " ^ name found ^ ": convert it: `String(" ^ fitting.text ^ ")`"
  | Whole _, Number -> rounding_fix ~text:fitting.text ~is_division:fitting.is_division ~convert
  | _ -> "a Map's key or a Set's item is a string, an i32 or an i64, not " ^ name found ^ ": key by a string or an integer id"

(* Whether [text] is a bare name, a local's: a letter, `_` or `$`, then
   those or digits. *)
let is_local_name text : bool =
  let is_start c : bool = match c with 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' -> true | _ -> false in
  let is_part c : bool = is_start c || match c with '0' .. '9' -> true | _ -> false in
  text <> "" && is_start text.[0] && String.for_all is_part text

let fix (known : Known.known) fitting =
  let target = name fitting.shape in
  let convert = match fitting.shape with Number -> "toNumber" | Whole I32 -> "toI32" | Whole I64 -> "toI64" | _ -> "" in
  let is_array_place : bool = match fitting.shape with Array_of _ -> true | _ -> false in
  let is_collection_place : bool = match fitting.shape with Map_of _ | Set_of _ -> true | _ -> false in
  let typed_place found = "type " ^ fitting.place ^ " as `" ^ name found ^ "`" in
  let is_convertible found : bool = convert <> "" && Typing_shapes.is_numeric found in
  match known with
  | (Declared found | Plain found) when fitting.is_key_place && (not (Kava_types.is_key found)) && not (is_convertible found) ->
    key_fix ~found fitting ~convert
  | Literal when fitting.is_key_place -> key_fix ~found:Number fitting ~convert
  | Declared (Array_of _ as found) when is_array_place -> "an array changes in place, so its item type is exact: " ^ typed_place found
  | (Declared found | Plain found) when is_convertible found -> conversion_fix ~found fitting ~convert
  | Declared found | Plain found -> typed_place found
  | Literal -> "type " ^ fitting.place ^ " as `number`"
  | Unassigned -> "give `" ^ fitting.text ^ "` a " ^ target ^ " where it is " ^ "declared: `let " ^ fitting.text ^ ": " ^ target ^ " = ...`"
  | Unknown { subject; why } -> (
    let named = match subject_text subject with "" -> fitting.text | text -> text in
    let result_fix callee =
      "give `" ^ callee ^ "` the result type `" ^ target ^ "`, declared by name: `function " ^ callee ^ "(...): " ^ target ^ "`"
    in
    (* An array of n items made in place: its item type written, filled. *)
    let filled_fix = "make it filled, with its item type: `new Array<" ^ (match fitting.shape with Array_of item -> name item | _ -> "T") ^ ">(n).fill(v)`" in
    let made_fix made = "declare it with its type where it is made: `const m: " ^ target ^ " = new " ^ made ^ "()`" in
    match why with
    | Untyped_parameter -> "type the parameter `" ^ named ^ "` as `" ^ target ^ "`"
    | Given_both _ | Given_by_pattern | Starts_as_literal | Declared_valueless -> "type `" ^ named ^ "` where it is declared: `let " ^ named ^ ": " ^ target ^ " = ...`"
    | Call_untyped callee -> result_fix callee
    (* A callee of no function type carries no name a declaration could
       take, so the fix names the placeholder `f`. *)
    | Named_untyped _ | Untyped_callee -> result_fix "f"
    | Index_not_integer _ | Index_unknown _ ->
      "an index is a whole number, and a read outside the array traps: " ^ "type the index `i32` where it is declared, or convert it: `toI32(...)`"
    | Made_untyped Made_map -> made_fix "Map"
    | Made_untyped Made_set -> made_fix "Set"
    | Made_untyped Made_array | Array_holes -> filled_fix
    | Item_of_untyped_array root ->
      let array = Expression_text.spelling root in
      String.concat " "
        [ "type `" ^ array ^ "` where it is declared,"; "`const " ^ array ^ ": " ^ target ^ "[] = ...`, and loop";
          "`for (const item of " ^ array ^ ")`, where each item has its type" ]
    | May_be_undefined -> "`" ^ named ^ "` may be `undefined`: walk the items with " ^ "`for (const item of ...)` instead, where each has its type"
    | Builtin -> "`" ^ named ^ "` is a builtin kava gives no type: " ^ "write a " ^ target ^ " value in its place"
    | Integer_literals_alone ->
      "integer literals take their type from where they go: type the array " ^ "where it is written: `const " ^ named ^ ": i64[] = [...]`, or `i32[]`"
    | Loop_head_item ->
      "write the array as a typed const before the loop, and loop over it: " ^ "`const items: " ^ target ^ "[] = [...]; for (const " ^ named ^ " of items)`"
    | Field_of_untyped_item root ->
      let array = Expression_text.spelling root in
      "type `" ^ array ^ "` where it is declared, as an array of its items' type: " ^ "`const " ^ array ^ ": <item type>[] = ...`"
    | Loop_head_rows ->
      "write the rows as records of a type before the loop, " ^ "and read their fields: " ^ "`const rows: { <field>: <type>, ... }[] = [...]; "
      ^ "for (const row of rows)`"
    | Unknown_item -> "type the array or the Map the loop walks where it is declared: " ^ "`const items: " ^ target ^ "[] = ...`, or `Map<K, V>`"
    | Entry_taken_apart -> "name the entry's two parts, `for (const [key, value] of m)`, " ^ "and read the value's fields"
    | Fits_no_type -> "give " ^ fitting.place ^ " a " ^ target ^ " value on every way there"
    | Closure_made _ | Closure_used _ -> closure_fix
    | Parameter_called _ -> passed_function_fix
    | Builtin_arithmetic (Some root) -> typed_root_fix root
    (* The place's own record type when the object goes there whole. *)
    | Untyped_object_literal when (match fitting.shape with Union _ -> true | _ -> false) ->
      "give `" ^ named ^ "` its union type where it is written: `const " ^ named ^ ": " ^ target ^ " = { tag: ..., ... }`"
    | Untyped_object_literal when (match fitting.shape with Record _ -> true | _ -> false) ->
      "give `" ^ named ^ "` its record type where it is written: `const " ^ named ^ ": " ^ target ^ " = { ... }`"
    | Untyped_object_literal -> "give `" ^ named ^ "` a record type where it is written: " ^ "`const " ^ named ^ ": { <field>: <type>, ... } = { ... }`"
    | Unknown_receiver receiver -> "type `" ^ Expression_text.spelling receiver ^ "` where it comes from, " ^ "as the type it holds"
    (* A pattern's names take no type (section 2.16), so the fix is the read. *)
    | Taken_apart ->
      "a pattern's names have no type: read the part from the typed value " ^ "itself, a field `<value>." ^ named ^ "` or an item `<array>[i]`"
    (* A Map or a Set made with no type, read through the local that holds
       it: the local is typed where it is declared, which types the source
       made there (q174). The `new` may carry its type instead,
       `new Map<K, V>(...)`. *)
    | Unproved_instance when is_collection_place && is_local_name fitting.text ->
      "type `" ^ fitting.text ^ "` where it is declared: `let " ^ fitting.text ^ ": " ^ target ^ " = ...`"
    (* An array made by `Array(n)`, `Array.from(...)` or `new Array(n)`
       at a typed place: kava's array of n items is made filled. *)
    | _ when is_array_place && List.exists (fun prefix -> String.starts_with ~prefix named) [ "Array("; "Array.from("; "new Array(" ] -> filled_fix
    | _ when convert <> "" -> "convert it to its type where it comes from: `" ^ convert ^ "(...)` " ^ "of a number, or annotate its source as `" ^ target ^ "`"
    | _ -> "annotate where `" ^ named ^ "` comes from as `" ^ target ^ "`")

let fit_refusal (known : Known.known) fitting =
  if Typing_shapes.is_fit known fitting.shape then None
  else
    let wanted = fitting.place ^ " is " ^ name fitting.shape in
    let mismatch found = "`" ^ fitting.text ^ "` is " ^ name found ^ ", and " ^ wanted ^ ": " ^ fix known fitting in
    Some
      (match known with
       | Declared found -> mismatch found
       (* An inferred array (KavaTypingReads.agreed_item) is held by no type. *)
       | Plain found when Typing_shapes.is_changeable found ->
         let inferred = "an array written with no type, which untyped code may change" in
         let typed = "give it its type where it is written: `const " ^ fitting.text ^ ": " ^ name found ^ " = ...`" in
         "`" ^ fitting.text ^ "` is " ^ inferred ^ ", and " ^ wanted ^ ": " ^ typed
       | Plain found -> mismatch found
       | Literal -> "`" ^ fitting.text ^ "` is a number, and " ^ wanted ^ ": " ^ fix known fitting
       | Unassigned -> "`" ^ fitting.text ^ "` has no known type (it is never given a value), and " ^ wanted ^ ": " ^ fix known fitting
       | Unknown { subject; why } ->
         let said =
           match subject_text subject with "" -> "it " ^ reason why | text when text = fitting.text -> "it " ^ reason why | text -> "`" ^ text ^ "` " ^ reason why
         in
         "`" ^ fitting.text ^ "` has no known type (" ^ said ^ "), and " ^ wanted ^ ": " ^ fix known fitting)

let pattern_write_refusal local shape =
  let typed = "`" ^ local ^ "` is " ^ name shape in
  let given = "a pattern gives it a value with no known type" in
  let held = "where its value is held to its type" in
  let by_itself = "write `" ^ local ^ "` by itself, `" ^ local ^ " = ...`, " ^ held in
  typed ^ ", and " ^ given ^ ": " ^ by_itself ^ ", or bind the pattern's values to new names"

let comparator_name = "the comparator"

let function_name_text = function Named_function named -> "`" ^ named ^ "`" | Comparator -> comparator_name | Anonymous -> "the function"

let join_operator_text = function And_join -> "&&" | Or_join -> "||" | Nullish_join -> "??" | Conditional_join -> "?:"

let untyped_place_text = function
  | Function_result named -> function_name_text named ^ " has no result type"
  | Enclosing_array -> "the array it goes in has no type"
  | Enclosing_object -> "the object it goes in has no type"
  | Property_target target -> "`" ^ Expression_text.target_spelling target ^ "` is a property of a value with no known type"
  | Item_target target -> "`" ^ Expression_text.target_spelling target ^ "` is an item of a value with no known type"
  | Untyped_method method_name -> "`" ^ method_name ^ "` is a method of a value with no known type"
  | Local_method (method_name, receiver) -> "`" ^ method_name ^ "` is a method of `" ^ receiver ^ "`, " ^ "which has no type"
  | Untyped_code function_name -> "`" ^ function_name ^ "` is untyped code"
  | Untyped_destination -> "what it is given to is untyped code"
  | Untyped_parameter_place (function_name, parameter) -> "`" ^ function_name ^ "`'s parameter `" ^ parameter ^ "` is untyped"
  | Untyped_parameters function_name -> "`" ^ function_name ^ "`'s parameters have no type"
  | Parameter_missing function_name -> "`" ^ function_name ^ "` has no parameter there"
  | Thrown -> "a `throw` hands it to an untyped `catch`"
  | Accumulated -> "it would be `reduce`'s accumulator, an untyped parameter"
  | Free_name free -> "it is given to `" ^ free ^ "`, a name with no place the type rules see"
  | Function_value holder -> "`" ^ holder ^ "` is a function value, which Kava can't type yet"
  | Joined { other; operator; fix = _ } -> "it meets `" ^ Expression_text.spelling other ^ "` at `" ^ join_operator_text operator ^ "` with no type in common"

let reserved_name_refusal name = "type: `" ^ name ^ "` is kava's own conversion: a program may not declare it: rename it"

let power_allowed =
  "`**` takes two i32s or two i64s (an integer literal takes the other side's type); " ^ "a power of numbers is `math_pow(x, y)` from kava/lib/math.kava, with no operator"

let unjudged_power_refusal = "type: this `**` isn't an integer power, since a program with no types holds no i32 or i64: " ^ power_allowed

let operator_verb : Ast.binary_operator -> string = function
  | Add -> "adds"
  | Subtract -> "subtracts"
  | Multiply -> "multiplies"
  | Divide -> "divides"
  | Remainder -> "takes the remainder of"
  | Power -> "raises"
  | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> "compares"
  | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> "combines"

let compound_text operator = Expression_text.operator_spelling operator ^ "="

(* A signature's parameter as a refusal writes it, a rest marked. *)
let rest_mark (parameter : Typing_shapes.parameter_types) = if parameter.is_rest then "..." else ""

let signature_text method_name (found : Typing_shapes.function_types option) =
  match found with
  | Some types ->
    let parameters =
      Long_lists.map
        (fun (parameter : Typing_shapes.parameter_types) ->
          let named = rest_mark parameter ^ parameter.name in
          match parameter.shape with Some shape -> named ^ ": " ^ Kava_types.spelling shape | None -> named)
        types.parameters
    in
    let result = match types.result with Typed_result shape -> ": " ^ Kava_types.spelling shape | Void_result -> ": void" | Untyped_result -> "" in
    "`" ^ method_name ^ "(" ^ String.concat ", " parameters ^ ")" ^ result ^ "`"
  | None -> "untyped"

type class_refusal =
  | Void_named
  | Typescript_named of string
  | Class_missing of string
  | Field_valueless of { owner : string; field_name : string; shape : Kava_types.shape }
  | Field_misspelled of { written : string; value : float; is_negated : bool; shape : Kava_types.shape }
  | Field_unliteral of { owner : string; field_name : string; shape : Kava_types.shape; written : string }
  | Field_redeclared of { class_name : string; member_name : string; own : Kava_types.shape; inherited : Kava_types.shape }
  | Field_over_method of { class_name : string; member_name : string }
  | Method_over_field of { class_name : string; member_name : string }
  | Method_retyped of { class_name : string; member_name : string; own : Typing_shapes.function_types option; inherited : Typing_shapes.function_types option }

let keeps = "a subclass's member keeps its parent's types"

let class_refusal_text refusal =
  let member class_name member_name why = "`" ^ class_name ^ "." ^ member_name ^ "` " ^ why in
  let declared field_name shape = field_name ^ ": " ^ name shape in
  "type: "
  ^
  match refusal with
  | Void_named -> "`void` is only a function's result, written `): void`; a value has a type: name it"
  | Typescript_named class_name ->
    "`" ^ class_name ^ "` is TypeScript's, and KavaScript has no such type: write the value's own type, "
    ^ "a scalar (`number`, `i64`, `string`, ...), an array, a record or a class"
  | Class_missing class_name -> "`" ^ class_name ^ "` names no class of this program: declare `class " ^ class_name ^ "`, or name a class it declares"
  | Field_valueless { owner; field_name; shape } ->
    "`" ^ owner ^ "`'s field `" ^ field_name ^ "` has no value: write `" ^ declared field_name shape ^ " = <a literal>;`"
  | Field_misspelled { written; value; is_negated; shape } ->
    let whole = (if is_negated then "-" else "") ^ Expression_text.number_text value in
    "`" ^ written ^ "` is spelled with a decimal point or an exponent, and an " ^ name shape ^ " takes an integer literal: write `" ^ whole ^ "`"
  | Field_unliteral { owner; field_name; shape = Union union; _ } ->
    Refusal_kinds.said Unbuilt
      ("`" ^ owner ^ "`'s field `" ^ field_name ^ "` is a `" ^ union.name ^ "`, and a class's field of a union type isn't built: "
     ^ "keep the union outside the class, in a local or in a record of its own")
  | Field_unliteral { owner; field_name; shape; written } ->
    "`" ^ owner ^ "`'s field `" ^ field_name ^ "` is given `" ^ written ^ "`, and a declared field's value is a literal of its type: write `"
    ^ declared field_name shape ^ " = <a literal>;` and set `this." ^ field_name ^ " = " ^ written ^ "` in the constructor"
  | Field_redeclared { class_name; member_name; own; inherited } ->
    member class_name member_name
      ("is `" ^ Kava_types.spelling own ^ "`, and the field it redeclares is `" ^ Kava_types.spelling inherited ^ "`: " ^ keeps)
  | Field_over_method { class_name; member_name } -> member class_name member_name ("is a field, and `" ^ member_name ^ "` above it a method: " ^ keeps ^ ": rename one")
  | Method_over_field { class_name; member_name } -> member class_name member_name ("is a method, and `" ^ member_name ^ "` above it a field: " ^ keeps ^ ": rename one")
  | Method_retyped { class_name; member_name; own; inherited } ->
    member class_name member_name
      ("is " ^ signature_text member_name own ^ ", and the method it overrides is " ^ signature_text member_name inherited ^ ": " ^ keeps)

(* ---- The walk's refusals (KavaTypingExpressions, Declarations,
   Statements, Functions, Reads, Locals), each without its `type: `,
   which the state adds. ---- *)

let decimal_literal_refusal shape value =
  "this literal is spelled with a decimal point or an exponent, and an " ^ name shape ^ " takes an integer literal: write `" ^ Expression_text.number_text value ^ "`"

let negative_zero_refusal shape = "an " ^ name shape ^ " has no -0: write `0`"

let i32_range_text = "from " ^ Printf.sprintf "%.0f" Kava_integers.i32_range.low ^ " to " ^ Printf.sprintf "%.0f" Kava_integers.i32_range.high

let i32_literal_range_refusal value = "`" ^ Expression_text.number_text value ^ "` is out of i32's range, " ^ i32_range_text ^ ": type it `i64`"

let global_read_refusal global = "`" ^ global ^ "` reaches every builtin by another name: call a builtin by its own name, where the rules hold it"

let read_early_refusal local (declared : Lexer.source_position) =
  "`" ^ local ^ "` is declared at line " ^ string_of_int declared.line ^ "; JavaScript throws if it's read before then: move the declaration up"

let function_value_refusal function_name =
  "`" ^ function_name ^ "` has a typed parameter, so it is called only by its name: it can't be taken as a value, since Kava has no function type yet: call `"
  ^ function_name ^ "(...)`"

let literal_given_refusal (given : Typing_state.literal_given) =
  let starts = "`" ^ given.local_name ^ "` starts as an integer literal, which gives it no type" in
  let fix =
    match given.widest with
    | Meets met -> "type `" ^ given.local_name ^ "` where it is declared: `let " ^ given.local_name ^ ": " ^ name met ^ " = ...`"
    | Apart (one, other) ->
      "no one type holds both " ^ Typing_shapes.articled_name one ^ " and " ^ Typing_shapes.articled_name other ^ ": write one to a typed local of its own"
  in
  "type: " ^ starts ^ ", and `" ^ given.text ^ "` gives it " ^ Typing_shapes.articled_name given.first ^ ": " ^ fix

let written_value_refusal ~written ~value ~local why = "`" ^ written ^ "` writes `" ^ value ^ "` to `" ^ local ^ "`: " ^ why

let own_local_refusal ~text ~what ~local ~typed ~(declared : Lexer.source_position option) =
  let declaration = match declared with Some place -> "its declaration at line " ^ string_of_int place.line | None -> "its declaration" in
  "`" ^ text ^ "` is " ^ what ^ ", and `" ^ local ^ "` " ^ typed ^ ", the type " ^ declaration ^ " gave it: write the value to a local of its own"

let inferred_array_text = "an array written with no type, which untyped code may change"

let kept_in_local_refusal ~local ~untyped shape =
  let named = name shape and typed_value = Typing_shapes.articled_name shape in
  let hides = "so " ^ typed_value ^ " written to it would hide a typed value from the rules" in
  let fix =
    "type `" ^ local ^ "` where it is declared, if every value it holds is " ^ typed_value ^ " (`let " ^ local ^ ": " ^ named
    ^ " = ...`), or write the value to a typed local of its own"
  in
  "`" ^ local ^ "` " ^ untyped ^ ", " ^ hides ^ ": " ^ fix

let kept_typed_refusal ~text shape place =
  let named = name shape in
  let fix =
    match place with
    | Function_result _ -> "give it the result type `" ^ named ^ "`"
    | Local_method (_, receiver) -> "type `" ^ receiver ^ "` where it is declared, as what it holds: `const " ^ receiver ^ ": <its type> = ...`"
    | Function_value _ -> "call the function by its own name, or keep a closure's state in a record and pass it to named functions"
    | Untyped_parameter_place _ | Untyped_parameters _ | Parameter_missing _ -> "type that parameter as `" ^ named ^ "`"
    | Enclosing_array | Enclosing_object -> "write it with a type: `const written: <its type> = ...`"
    | Joined { fix = Type_the_place; other; _ } ->
      "give the place the value goes to the type `" ^ named ^ "`, so `" ^ Expression_text.spelling other ^ "` takes it: `const <its name>: " ^ named ^ " = ...`"
    | Joined { fix = Type_the_name local; _ } -> "type `" ^ local ^ "` where it is declared: `let " ^ local ^ ": " ^ named ^ " = ...`"
    | Joined { fix = Type_the_parameter parameter; _ } -> "type the parameter `" ^ parameter ^ "`: `" ^ parameter ^ ": " ^ named ^ "`"
    | Joined { fix = Other_type theirs; other; _ } ->
      "`" ^ Expression_text.spelling other ^ "` is " ^ name theirs ^ ", another type: keep the two apart, each in a local of its own type"
    | Joined { fix = Type_the_source; other; _ } -> "annotate where `" ^ Expression_text.spelling other ^ "` comes from as `" ^ named ^ "`"
    | _ -> "type that value as the type it holds, or keep `" ^ text ^ "` from it"
  in
  "`" ^ text ^ "` is " ^ named ^ ", and " ^ untyped_place_text place ^ ", so untyped code could change it: " ^ fix

(* A typed Map's source that isn't its pairs written in place. *)
(* `new Array(n).fill(v)`'s length, which is a whole number. *)
let array_length_refusal ~text found =
  "`" ^ text ^ "` is an array's length, a whole number, and it is " ^ found ^ ": give it an integer type, or convert it, `toI32(" ^ text ^ ")`"

(* `new Array<T>(n)` not filled where it is made. *)
let array_holes_refusal item =
  "`new Array<" ^ name item ^ ">(n)` has holes until it is filled: fill it where it is made, `new Array<" ^ name item ^ ">(n).fill(v)`"

let map_source_refusal ~text map =
  "`" ^ text ^ "` is the source of a " ^ name map ^ ", which is made from its pairs written in place: "
  ^ "write them, `new Map([[key, value], ...])`, or make it empty, `new Map()`, and add each with `set(key, value)`"

(* An item of a typed Map's source that isn't a `[key, value]` written out. *)
let map_pair_refusal ~text map =
  "`" ^ text ^ "` is an item of a " ^ name map ^ "'s source, and each is a pair written out: write `[key, value]`"

(* A typed Set's source not written in place whose items aren't the Set's
   [item]: [found], its items' type where it is known. *)
let set_source_refusal ~text ~item ~(found : Kava_types.shape option) =
  let said = match found with Some found -> "its items are " ^ name found ^ ", not " ^ name item | None -> "its items aren't known to be " ^ name item in
  "`" ^ text ^ "` is the source of a " ^ name (Kava_types.Set_of item) ^ ", and " ^ said ^ ": "
  ^ "write them in place, `new Set([item, ...])`, or make it empty, `new Set()`, and add each with `add(item)`"

let rest_array_refusal ~text ~array ~place shape =
  "`" ^ text ^ "` is " ^ name array ^ ", and " ^ place ^ " is " ^ name shape ^ ": each argument there is one item: pass its items one by one"

let shared_item_refusal ~text ~is_bare_loan array =
  let shares = "`" ^ text ^ "`: an item read of a " ^ name array ^ " would share the item, which can change: " in
  Refusal_kinds.said Fact_left_out
    (if is_bare_loan then shares ^ "lend it to the call, `lent " ^ text ^ "`"
     else
       shares ^ "pass it straight to a function's `lent` parameter (`f(lent " ^ text
       ^ ")`), or loop with `for (const item of ...)`, where each item is lent in place")

let field_missing_refusal ~object_text record key =
  "`" ^ object_text ^ "` is " ^ name record ^ ", which has no field `" ^ key ^ "`: add `" ^ key ^ "` to its type"

let method_value_refusal ~text class_name =
  "`" ^ text ^ "` is a method of class `" ^ class_name ^ "`, whose `this` is typed: as a value it could be called with any other `this`: call it, `" ^ text
  ^ "(...)`, or hand on a function that does, `() => " ^ text ^ "()`"

let field_called_refusal ~text ~key class_name = "`" ^ text ^ "`: `" ^ key ^ "` is a field of class `" ^ class_name ^ "`, not a method: call a method it declares"

let method_missing_refusal ~text ~key class_name = "`" ^ text ^ "`: class `" ^ class_name ^ "` has no method `" ^ key ^ "`: declare it among its members"

let field_undeclared_refusal ~text ~key class_name =
  "`" ^ text ^ "`: class `" ^ class_name ^ "` declares no field `" ^ key ^ "`: declare it among `" ^ class_name ^ "`'s members: `" ^ key
  ^ ": <its type> = <a literal>;`"

let extra_field_refusal ~key record = "this object has a field `" ^ key ^ "`, which `" ^ name record ^ "` lacks: drop it, or add it to the type"

let later_spread_refusal = "a record update spreads one record first, then its new fields: write `{ ...a, f: v }`"

let lacking_field_refusal ~field_name record = "this object lacks the field `" ^ field_name ^ "` of `" ^ name record ^ "`: write `" ^ field_name ^ ": ...`"

let misspelled_operand_refusal ~text shape value =
  "`" ^ text ^ "`: a literal is spelled with a decimal point or an exponent, and an " ^ name shape ^ " takes an integer literal: write `"
  ^ Expression_text.number_text value ^ "`"

let power_assignment_refusal = "`**=` isn't built: write `x = x ** e`"

let power_range_refusal ~literal (integer_type : Kava_integers.integer_type) =
  let range = Kava_integers.range integer_type in
  "`" ^ literal ^ "` is out of " ^ name (Whole integer_type) ^ "'s range, from " ^ Printf.sprintf "%.0f" range.low ^ " to " ^ Printf.sprintf "%.0f" range.high
  ^ ": no integer type holds it"

let power_refusal power_text = "`" ^ power_text ^ "` isn't an integer power: " ^ power_allowed

(* Two types on one operator: two numbers are converted (section 2.2's
   widening); kava has no conversion between any other two types, so their
   refusal names none (`toI64` of a record would not compile). A boolean
   beside a number is made one by a choice, [narrow] the boolean; a string
   compared with a number by the number written as a string, [narrow] the
   number; a string in arithmetic names none, as two other types. *)
let mixed_refusal ~text ~operator ~(narrow : string) one other =
  let is_compared : bool = match (operator : Ast.binary_operator) with Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> true | _ -> false in
  let is_text : bool = one = Kava_types.Text || other = Kava_types.Text in
  if (not (Typing_shapes.is_numeric one || Typing_shapes.is_numeric other)) || (is_text && not is_compared) then
    "`" ^ text ^ "` " ^ operator_verb operator ^ " " ^ name one ^ " and " ^ name other
    ^ ", two types, and an operator takes two values of one type: give both values one type"
  else if one = Kava_types.Boolean || other = Kava_types.Boolean then
    "`" ^ text ^ "` " ^ operator_verb operator ^ " " ^ name one ^ " and " ^ name other ^ ", and a boolean is no number: write `(" ^ narrow ^ " ? 1 : 0)`"
  else if is_text then
    "`" ^ text ^ "` " ^ operator_verb operator ^ " " ^ name one ^ " and " ^ name other ^ ": convert one (`String(" ^ narrow ^ ")`)"
  else
  let convert = if one = Kava_types.Number || other = Kava_types.Number then "toNumber" else "toI64" in
  let is_rounded : bool = (one = Whole I64 || other = Whole I64) && (one = Number || other = Number) in
  let reason = if is_rounded then ", and " ^ i64_to_number_why else "" in
  "`" ^ text ^ "` " ^ operator_verb operator ^ " " ^ name one ^ " and " ^ name other ^ reason ^ ": convert one (`" ^ convert ^ "(" ^ narrow ^ ")`)"

(* A `typeof` compared with a string it never answers (Typeof_answers). *)
let typeof_answer_refusal ~text ~(operator : Ast.binary_operator) ~missed =
  let always = match operator with Strict_not_equal -> "true" | _ -> "false" in
  "`" ^ text ^ "` is always " ^ always ^ ": `typeof` never answers " ^ Printf.sprintf "%S" missed ^ "; its answers are "
  ^ String.concat ", " (List.rev (List.rev_map (Printf.sprintf "%S") Typeof_answers.answers))

let bitwise_refusal ~text shape = "`" ^ text ^ "` takes i32s, and its operands are " ^ name shape ^ ": JavaScript would cut their bits to 32: convert them, `toI32(...)`"

let scalar_operands_refusal ~text ~operator shape = "`" ^ text ^ "` " ^ operator_verb operator ^ " " ^ name shape ^ "s, which aren't numbers"

let integer_division_refusal ~text ~(left : string) ~(right : string) shape =
  "`" ^ text ^ "` divides " ^ name shape ^ "s, and its answer is a fraction: write `divTrunc(" ^ left ^ ", " ^ right
  ^ ")`, or convert both (`toNumber`)"

let bit_not_refusal ~operand shape =
  let text = Expression_text.spelling operand in
  "`~" ^ text ^ "` takes an i32, and `" ^ text ^ "` is " ^ name shape ^ ": JavaScript would cut its bits to 32: convert it, `toI32(...)`"

let typed_function_assigned_refusal local = "`" ^ local ^ "` has a typed parameter: it takes no new value: declare a new name"

let step_refusal ~text ~local shape = "`" ^ text ^ "` steps a number, and `" ^ local ^ "` is " ^ name shape

let typed_member_reach_refusal ~text ~object_text method_name =
  "`" ^ text ^ "`: `" ^ object_text ^ "` has no known type, and a typed class has a member `" ^ method_name ^ "`, which this call could reach: type `" ^ object_text ^ "`"

(* Two arguments of one call that reach one array (Steve 12-17:
   "I think we should just refuse this. There's almost never a reason to
   pass the same array twice"). *)
let shared_arguments_refusal ~function_name ~first ~second ~first_text ~second_text =
  "`" ^ function_name ^ "` is given one array twice: `" ^ second_text ^ "` (its parameter `" ^ second ^ "`) is, holds or is part of `" ^ first_text
  ^ "` (its parameter `" ^ first ^ "`): give the call two arrays, copying one (`[...xs]`), or give it one"

let spread_parameters_refusal function_name = "a spread can't give `" ^ function_name ^ "`'s typed parameters their values: pass each one"

let extra_argument_refusal ~function_name ~parameters ~arguments =
  let counted count noun = string_of_int count ^ " " ^ noun ^ if count = 1 then "" else "s" in
  "`" ^ function_name ^ "` takes " ^ counted parameters "parameter" ^ ", and this call passes " ^ counted arguments "argument"
  ^ ": pass exactly one for each parameter (JavaScript would drop the rest)"

let missing_argument_refusal ~function_name ~parameter shape = "`" ^ function_name ^ "`'s parameter `" ^ parameter ^ "` is " ^ name shape ^ ", and this call gives it no value"

let spread_place_refusal shape = "a spread into a " ^ name shape ^ "'s place isn't proved: write each argument out"

let rest_type_refusal ~parameter shape =
  let spelled = Kava_types.spelling shape in
  "`..." ^ parameter ^ "` holds an array of the arguments from its place on, and `" ^ spelled ^ "` is no array's type: type it `" ^ spelled ^ "[]`"

let named_function_expression_refusal self_name =
  "the named function expression `" ^ self_name ^ "` isn't typed by kava yet: declare `function " ^ self_name ^ "(...)` by name and call it"

let function_taken_refusal = "a function with a typed parameter is called only by its name, so it can't be taken as a value here: declare it by name and call it"

let reaches_end_refusal function_name shape =
  let named = function_name_text function_name in
  named ^ " can reach its end, which gives `undefined`, and its result is " ^ name shape ^ ": end each way with a `return`"

let valueless_refusal local shape = "`" ^ local ^ "` is " ^ name shape ^ ", and it has no value: write `= <a value>`"

let throw_refusal = "`throw` is refused in typed KavaScript, since a typed program catches nothing: return a value that says what went wrong, or let a trap stop the program"

let try_refusal = "`try` is refused in typed KavaScript, since a trap can't be caught: return a value that says what went wrong, and test it where it is called"

let comparator_answer_refusal text =
  "a comparator answers a number, which `sort` orders by, and `" ^ text ^ "` isn't one: write `(a, b) => a - b`, or `a < b ? -1 : 1`"

let void_return_refusal function_name =
  let named = function_name_text function_name in
  named ^ "'s result is `void`, so a `return` gives no value: write `return;`, or give " ^ named ^ " its result's type"

let void_value_refusal ~callee ~is_said =
  if is_said then
    "`" ^ callee ^ "`'s result is `void`, so its call gives no value to use here: call it as a statement of its own, or give `" ^ callee
    ^ "` its result's type"
  else
    "`" ^ callee ^ "` returns no value (no `return` in its body gives one), so its call gives no value to use here: call it as a statement of its own, or return a value from `"
    ^ callee ^ "` and give it its result's type"

let result_place function_name = match function_name with Anonymous -> "the function's result" | _ -> function_name_text function_name ^ "'s result"

let expect_refusal ~text known = "an `expect` states a boolean, and `" ^ text ^ "` is " ^ known_text known ^ ": compare it (`===`)"

let unmet_expect_refusal = "type: an `expect` states a comparison or a call, not a lone literal"
let wrap_i64_refusal =
  "`wrapI64` is refused: an i64 here holds at most ±(2^53 - 1), so 64-bit wrapping isn't defined for it: use `wrapI32`, or check the value's range explicitly"

let two_values_refusal conversion = "`" ^ conversion ^ "` takes two values, `" ^ conversion ^ "(a, b)`"

let integer_quotient_refusal ~text known = "`" ^ text ^ "` divides two i32s or two i64s, and " ^ known_text known ^ " isn't one: write `Math.floor(a / b)` on numbers"

let one_value_refusal conversion = "`" ^ conversion ^ "` takes one value: `" ^ conversion ^ "(x)`"

let conversion_value_refusal ~said conversion = said ^ ": `" ^ conversion ^ "` takes an i32, an i64 or a number"

let numberless_text text = "`" ^ text ^ "` is no number"

let wrap_value_refusal text = "`" ^ text ^ "` is no number: `wrapI32` takes an i32, an i64 or a number"

let items_handed_refusal ~text array =
  "`" ^ text ^ "` hands the items of a " ^ name array ^ " to untyped code, which could change them: loop with `for (const item of ...)`, where each item keeps its type"

let comparator_unseen_refusal ~text array =
  "`" ^ text ^ "` hands the items of a " ^ name array
  ^ " to a comparator the rules don't see, which could change them: write the comparator at the call, `(a, b) => compare(a, b)`, where `a` and `b` take the items' type"

let concat_scalar_refusal ~text ~argument =
  "`" ^ text ^ "`: `concat` joins two arrays, and `" ^ argument ^ "` is no array: push one value with `push(v)`, or pass an array, `xs.concat([v])`"

let unknown_array_method_refusal method_name array =
  "`" ^ method_name ^ "` on a " ^ name array ^ " isn't among the methods the type rules know: use `push`, `pop`, `includes`, `indexOf`, `join`, `slice` or `filter`, or a loop"

let comparator_parameters_refusal = "a comparator takes exactly two plain parameters, the two items it compares: write `(a, b) => ...`, and read the items' parts inside it"

let array_slot_refusal ~parameter array =
  let named = match parameter with Some parameter -> "`" ^ parameter ^ "`" | None -> "the parameter there" in
  named ^ " would be the " ^ name array ^ " itself, which untyped code could change: name the array"

let rest_slot_refusal array =
  "a rest parameter would take the " ^ name array ^ " itself, which untyped code could change: name each parameter, and the array by its own name"

let callback_placed_refusal method_name array =
  "`" ^ method_name ^ "`'s callback on a " ^ name array ^ " must be written in place, so its parameters can be held: write `." ^ method_name ^ "((item) => ...)`"

let typed_member_write_refusal ~written ~object_text key =
  "`" ^ written ^ "`: `" ^ object_text ^ "` has no known type, and a typed class has a member `" ^ key ^ "`, which this write could reach: type `" ^ object_text
  ^ "` as the class it holds"

let array_property_refusal ~key array =
  "a " ^ name array ^ "'s `" ^ key ^ "` isn't written: its items would no longer be its type: make a new array: `xs.slice(0, n)`"

let stepped_field_refusal ~written shape = "`" ^ written ^ "` is stepped as a number, and it is " ^ name shape ^ ": type it as a number"

let store_index_refusal ~written ~key =
  "`" ^ written ^ "` stores at `" ^ key
  ^ "`, which is no integer: an index is a whole number, and a store outside the array traps: type the index `i32` where it is declared, or convert it: `toI32(...)`"

let item_changed_refusal ~written array =
  "`" ^ written ^ "` is changed from its old value, an item of a " ^ name array ^ ", which may be `undefined`: write it a new value: `" ^ written ^ " = <a value>`"

let stepped_text (step : Ast.step) (fixity : Ast.fixity) target =
  let operator = match step with Increment -> "++" | Decrement -> "--" in
  match fixity with Prefix -> operator ^ target | Postfix -> target ^ operator

let unknown_collection_method_refusal ~text ~method_name ~owner ~known =
  "`" ^ text ^ "`: `" ^ method_name ^ "` on a " ^ name owner ^ ", with these arguments, isn't among the methods the type rules know: " ^ known

let map_methods_known = "use `get`, `take`, `set`, `has` or `delete`, or walk `m.keys()` or `m.values()` with `for...of`"

let set_methods_known = "use `add`, `has` or `delete`, or walk it with `for...of`"

let changeable_parts_refusal shape =
  "a pattern takes a " ^ name shape ^ " apart, and its untyped names could change the parts: read its parts by their typed name instead"

let method_taken_refusal ~key class_name =
  "`" ^ key ^ "` is a method of class `" ^ class_name ^ "`, whose `this` is typed: taken out as a value it could be called with any other `this`: call it on its instance"

let pattern_place_refusal ~written ~(target : Ast.target) shape =
  let fix =
    match (shape, target) with
    | Kava_types.Array_of _, To_member (_, "length") -> "make a new array: `xs.slice(0, n)`"
    | Array_of _, To_member _ -> "an array's properties aren't written: write its items by index"
    | (Map_of _ | Set_of _), _ -> "change it by its methods"
    | _ -> "write it by `" ^ written ^ " = <a value>`"
  in
  "`" ^ written ^ "` is a place of a " ^ name shape ^ ", and a pattern can't hold what it writes to a type: " ^ fix

let shared_field_refusal ~text ~field_name =
  "a record update of `" ^ text ^ "` would share its field `" ^ field_name ^ "`, which can change, between the two records: build the new record's fields out"

let other_record_refusal ~text found record =
  "a record update spreads a record of the type it makes: `" ^ text ^ "` is " ^ name found ^ ", not " ^ name record ^ ": spread a " ^ name record ^ ", or write each field out"

let record_spread_refusal said = "a record update spreads a record of the type it makes: " ^ said

let unrecorded_text ~text record = "`" ^ text ^ "` isn't a " ^ name record

(* ---- Tagged unions (LANGUAGE.md, "Tagged unions") ---- *)

let quoted_tags (union : Kava_types.union) = String.concat ", " (Long_lists.map (fun tag -> "\"" ^ tag ^ "\"") (Kava_types.tags union))

let union_switch_refusal ~text (union : Kava_types.union) =
  let first = match Kava_types.tags union with tag :: _ -> tag | [] -> "A" in
  Refusal_kinds.said Unbuilt
    (Printf.sprintf "a `switch` on `%s`, a `%s`'s tag, isn't built: test it with if and else, `if (%s === \"%s\") { ... } else { ... }`" text union.name text first)

let union_field_missing_refusal ~text ~key (union : Kava_types.union) =
  Refusal_kinds.said Wrong (Printf.sprintf "`%s`: no variant of `%s` has a field `%s`; its tags are %s" text union.name key (quoted_tags union))

let union_unnarrowed_refusal ~text ~local ~key ~(having : Kava_types.variant list) (union : Kava_types.union) =
  let named = String.concat " and " (Long_lists.map (fun (v : Kava_types.variant) -> "\"" ^ v.tag ^ "\"") having) in
  let test = match having with [ only ] -> Printf.sprintf "`%s.tag === \"%s\"`" local only.tag | _ -> Printf.sprintf "`%s.tag`" local in
  Refusal_kinds.said Fact_left_out
    (Printf.sprintf "`%s`: only the %s variant%s of `%s` ha%s `%s`: test %s first, and read `%s` where the test holds" text named
       (if List.length having = 1 then "" else "s") union.name (if List.length having = 1 then "s" else "ve") key test text)

let union_closure_written_refusal ~text ~local =
  Refusal_kinds.said Wrong
    (Printf.sprintf "`%s`: a function gives `%s` a value, so a test of its tag can't hold where the field is read: give it its values in the code that declares it, or bind the value to a `const` first" text local)

let union_path_refusal ~text ~receiver_text ~key =
  let is_word c : bool = c = '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') in
  let name = match List.rev (String.split_on_char '.' receiver_text) with last :: _ when last <> "" && String.for_all is_word last -> last | _ -> "value" in
  Refusal_kinds.said Fact_left_out
    (Printf.sprintf "`%s` reads a union's field through `%s`, which no test narrows: bind it to a name first, `const %s = %s;`, then test `%s.tag` and read `%s.%s`" text receiver_text name receiver_text name name key)

let union_tag_missing_refusal ~tag (union : Kava_types.union) =
  Refusal_kinds.said Wrong (Printf.sprintf "`%s` has no variant \"%s\": its tags are %s" union.name tag (quoted_tags union))

let union_literal_refusal (union : Kava_types.union) =
  let first = match Kava_types.tags union with tag :: _ -> tag | [] -> "A" in
  Refusal_kinds.said Wrong
    (Printf.sprintf "a `%s` is written with its tag first, a string literal, and its fields after it, with no spread: `{ tag: \"%s\", ... }`" union.name first)

let union_written_refusal ~written (union : Kava_types.union) =
  Refusal_kinds.said Wrong
    (Printf.sprintf "`%s` changes a field of a `%s`, and a union is a value that can't change: build a new one, `{ tag: ..., ... }`, and give it to the name" written union.name)

let union_compared_refusal ~text =
  Refusal_kinds.said Wrong (Printf.sprintf "`%s` compares unions, which are values with no identity: compare their tags, `.tag`, and their fields" text)

let union_tag_never_refusal ~text ~operator ~tag (union : Kava_types.union) =
  let answer = match (operator : Ast.binary_operator) with Strict_not_equal -> "true" | _ -> "false" in
  Refusal_kinds.said Wrong (Printf.sprintf "`%s` is always %s: `%s` has no variant \"%s\"; its tags are %s" text answer union.name tag (quoted_tags union))

let union_field_lacking_refusal ~tag ~key (union : Kava_types.union) =
  Refusal_kinds.said Wrong (Printf.sprintf "this `%s` tagged \"%s\" lacks its field `%s`: write `%s: ...`" union.name tag key key)

let union_field_extra_refusal ~tag ~key (union : Kava_types.union) =
  Refusal_kinds.said Wrong (Printf.sprintf "this `%s` tagged \"%s\" has a field `%s`, which that variant lacks: drop it, or tag it with a variant that has it" union.name tag key)

let union_taken_apart_refusal (union : Kava_types.union) =
  Refusal_kinds.said Unbuilt (Printf.sprintf "a pattern taking a `%s` apart isn't built: read its fields by name, after a test of its tag" union.name)

let union_tag_ordered_refusal ~text ~operator =
  Refusal_kinds.said Wrong
    (Printf.sprintf "`%s` orders a union's tag, which names a variant and has no order of its own: compare a tag with `===` or `!==`, not `%s`" text
       (Expression_text.operator_spelling operator))

let union_field_types_refusal ~text ~local ~key (union : Kava_types.union) =
  Refusal_kinds.said Fact_left_out
    (Printf.sprintf "`%s`: the variants of `%s` give `%s` different types: test `%s.tag` first, and read `%s` where the variants left give it one type" text
       union.name key local text)
