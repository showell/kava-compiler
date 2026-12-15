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

(* Why an i64 doesn't meet a number, after what `is` it. *)
let rounded_i64_text what = "is " ^ what ^ ", and an i64 can exceed 2^53, where a number may round it"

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
  | Item_of_untyped_array _ -> "is an item read of an array with no known type"
  | Field_of_untyped_item array -> "is a field of an item of `" ^ Expression_text.spelling array ^ "`, " ^ "an array with no known type"
  | Index_not_integer (key, found) -> "is an item read at `" ^ Expression_text.spelling key ^ "`, which is " ^ name found ^ ", not an integer"
  | Index_unknown key -> "is an item read at `" ^ Expression_text.spelling key ^ "`, which has no known type"
  | Map_iterator (map, iterator) ->
    let walk = "walk it in place, `for (const k of " ^ Expression_text.spelling iterator ^ ")`" in
    "is an iterator of a " ^ name map ^ ": " ^ walk
  | Call_void callee -> "is a call of `" ^ callee ^ "`, whose result is `void`"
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

type fitting = { text : string; is_division : bool; place : string; shape : Kava_types.shape }

let fraction_why = "a number may hold a fraction or NaN, so name the rounding"

(* A number's fix for an integer's place: the rounding named, and
   `divTrunc` when the value is a division. *)
let rounding_fix ~text ~is_division ~convert =
  let divided = if is_division then ", or `divTrunc(a, b)` for a division rounded toward zero" else "" in
  fraction_why ^ ": `" ^ convert ^ "(Math.floor(" ^ text ^ "))`" ^ divided

(* The conversion a number type's value needs for another's place. *)
let conversion_fix ~(found : Kava_types.shape) fitting ~convert =
  match (found, fitting.shape) with
  | Whole I64, Number -> "an i64 can exceed 2^53, where a number may round it: write `toNumber(" ^ fitting.text ^ ")`"
  | Number, Whole _ -> rounding_fix ~text:fitting.text ~is_division:fitting.is_division ~convert
  | Whole I64, Whole I32 -> "an i64 may be past an i32's range: write `toI32(" ^ fitting.text ^ ")`, which traps when it is"
  | _ -> "convert it: `" ^ convert ^ "(" ^ fitting.text ^ ")`"

let fix (known : Known.known) fitting =
  let target = name fitting.shape in
  let convert = match fitting.shape with Number -> "toNumber" | Whole I32 -> "toI32" | Whole I64 -> "toI64" | _ -> "" in
  let is_array_place : bool = match fitting.shape with Array_of _ -> true | _ -> false in
  let typed_place found = "type " ^ fitting.place ^ " as `" ^ name found ^ "`" in
  match known with
  | Declared (Array_of _ as found) when is_array_place -> "an array changes in place, so its item type is exact: " ^ typed_place found
  | (Declared found | Plain found) when convert <> "" && Typing_shapes.is_numeric found -> conversion_fix ~found fitting ~convert
  | Declared found | Plain found -> typed_place found
  | Literal -> "type " ^ fitting.place ^ " as `number`"
  | Unassigned -> "give `" ^ fitting.text ^ "` a " ^ target ^ " where it is " ^ "declared: `let " ^ fitting.text ^ ": " ^ target ^ " = ...`"
  | Unknown { subject; why } -> (
    let named = match subject_text subject with "" -> fitting.text | text -> text in
    let result_fix callee =
      "give `" ^ callee ^ "` the result type `" ^ target ^ "`, declared by name: `function " ^ callee ^ "(...): " ^ target ^ "`"
    in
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
    | Untyped_object_literal when (match fitting.shape with Record _ -> true | _ -> false) ->
      "give `" ^ named ^ "` its record type where it is written: `const " ^ named ^ ": " ^ target ^ " = { ... }`"
    | Untyped_object_literal -> "give `" ^ named ^ "` a record type where it is written: " ^ "`const " ^ named ^ ": { <field>: <type>, ... } = { ... }`"
    | Unknown_receiver receiver -> "type `" ^ Expression_text.spelling receiver ^ "` where it comes from, " ^ "as the type it holds"
    (* A pattern's names take no type (section 2.16), so the fix is the read. *)
    | Taken_apart ->
      "a pattern's names have no type: read the part from the typed value " ^ "itself, a field `<value>." ^ named ^ "` or an item `<array>[i]`"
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
  "`**` takes two i32s or two i64s (an integer literal takes the other side's type); " ^ "any other power needs a function of your own, with no operator"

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
