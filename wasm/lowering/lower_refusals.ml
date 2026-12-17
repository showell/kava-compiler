(* The one allow-list of what the lowering compiles (the wasm design's 3.2,
   M3): each form it lowers has an arm here, and every other form falls to
   a refusal that names it. Lower trusts this walk: a form it meets that
   isn't listed is its caller's bug. W3's slice: numbers, integers and
   booleans in locals, globals and parameters; their operators; if, while,
   do, for, break and continue; top-level functions and their calls;
   Math's instruction methods; console.log of those values and of string
   literals; kava's conversions that keep their value (toNumber, and
   toI32 or toI64 of an integer that fits). W4 added the traps' checks,
   W5 strings. W6: arrays of every kind of value (literals with a typed
   place, or whose items name their type; index reads and stores; length,
   push and a string[]'s join; for-of) and objects (literals, field reads,
   writes and steps); printing either, another method of an array, and an
   empty `[]` with no type kava proves ("type it", the design's 3.5) are
   refused by name. *)

open Ast

(* What a refusal says of the program: a form this backend doesn't
   compile yet, or a module with exports breaking the page contract
   (Lower_exports.page_checked), which no later work compiles. *)
type kind = Lowering_gap | Page_contract

type refusal = { what : string; position : Lexer.source_position option; kind : kind }

exception Refused of refusal

let supported = "W6 compiles numbers, integers, booleans, strings, arrays, objects, Maps and Sets, if, loops, switch, functions, Math's instructions and console.log"

(* What a page's call may do (Lower_exports' contract), the page contract
   refusal's second half. *)
let page_allows =
  "a page's call may make values for its own use and write items in place; only `_start` keeps values in globals, and only a keep export grows an array the page passed"

let text r =
  let place = match r.position with Some p -> Printf.sprintf " (line %d, column %d)" p.line p.column | None -> "" in
  match r.kind with
  | Lowering_gap -> Printf.sprintf "not compiled yet: %s; %s%s" r.what supported place
  | Page_contract -> Printf.sprintf "breaks the page contract: %s; %s%s" r.what page_allows place

let refuse what position = raise (Refused { what; position; kind = Lowering_gap })

let math_methods = [ "floor"; "ceil"; "round"; "trunc"; "abs"; "sqrt"; "fround"; "min"; "max"; "imul" ]

let binary_name = function
  | Power -> Some "the operator `**`"
  | _ -> None  (* the arithmetic, comparing and bitwise (Node_kinds.is_bitwise) operators are lowered *)

(* Whether a kind's values are lowered: an array's only where its items
   have a layout (Item_layout). *)
(* An object's answer is read once per fields list (Value_kind.Fields_memo's
   reason): a width-n record used n times cost n^2. *)
let fields_lowered : bool Value_kind.Fields_memo.t = Value_kind.Fields_memo.create 16

let rec is_lowered_kind (kind : Value_kind.t) : bool =
  let is_lowered_shape shape : bool = match Value_kind.of_shape shape with Some k -> is_lowered_kind k | None -> false in
  match kind with
  | Array item -> Item_layout.of_item item <> None && is_lowered_shape item
  | Object fields when (match Union_facts.record_union fields with Some union -> Union_facts.slot_conflict union <> None | None -> false) -> false
  | Object fields -> (
      match Value_kind.Fields_memo.find_opt fields_lowered fields with
      | Some lowered -> lowered
      | None ->
          let lowered = List.for_all (fun (_, field) -> is_lowered_shape field) fields in
          Value_kind.Fields_memo.replace fields_lowered fields lowered;
          lowered)
  (* A Map's values are kept as an array's items are (Maps_runtime). *)
  | Map (_, value) -> Item_layout.of_item value <> None && is_lowered_shape value
  | Set _ -> true
  | Number | Integer | Boolean | Text -> true

(* A union in [kind] whose variants give one field name two types, which
   its union record can't hold (Union_facts.record_fields). *)
let union_conflict (kind : Value_kind.t option) : string option =
  let of_fields fields = Option.bind (Union_facts.record_union fields) Union_facts.slot_conflict in
  match kind with
  | Some (Object fields) | Some (Array (Record fields)) -> of_fields fields
  | _ -> None

let array_kind_refused ?kind position =
  (match union_conflict kind with
   | Some name -> refuse (Printf.sprintf "a union whose variants give the field `%s` two types (one name holds one type across a union's variants: rename one of them)" name) position
   | None -> ());
  refuse "an array or an object holding a value of no kind the lowering knows" position

let kind_named facts binding position =
  match Program_facts.binding_kind facts binding with
  | Some kind -> if not (is_lowered_kind kind) then array_kind_refused ~kind position
  | None -> refuse "a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set" position

(* The items' shape of the array [e], whose items have a layout, or the
   refusal [what]. *)
let lowered_items facts (e : expression) ~what position =
  match Node_kinds.natural facts e with
  | Some (Array item as kind) -> if is_lowered_kind kind then item else array_kind_refused position
  | _ -> refuse what position

(* Whether [e] goes where Lower.known puts a value of [wanted], the one
   rule of how a value meets its place: of that kind, an integer where a
   number is wanted (widened exactly), a bare number literal (no kind of
   its own, Node_kinds.natural) where either is wanted, or another node of
   no kind of its own (an object literal), which takes its place's.
   Untyped code reaches here with any kind (`~true`, `"7" | 0`,
   `"abcd".slice("1", 4)`): refused by [what], never kava's bug in the
   lowering. *)
let is_numeric (kind : Value_kind.t) : bool = match kind with Number | Integer -> true | Boolean | Text | Array _ | Object _ | Map _ | Set _ -> false

let rec is_bare_number (e : expression) : bool =
  match e with
  | Number _ -> true
  | Unary { operator = Negate | Plus | Bit_not; operand; _ } -> is_bare_number operand
  | Binary { operator; left; right; _ } -> not (Node_kinds.is_comparison operator) && is_bare_number left && is_bare_number right
  | _ -> false

let operand_wanted facts (e : expression) ~(wanted : Value_kind.t) ~what position =
  match Node_kinds.natural facts e with
  | None when Map_forms.is_made e -> if not (Map_forms.is_collection (Some wanted)) then refuse what position
  | None -> if is_bare_number e && not (is_numeric wanted) then refuse what position
  | Some kind when Value_kind.equal kind wanted -> ()
  | Some Integer when wanted = Number -> ()
  | Some _ -> refuse what position

let numeric_operand facts e ~what position = operand_wanted facts e ~wanted:Number ~what position

(* The methods the lowering compiles, by their receiver: the one list of
   each, which expression's arms ask first (a name off its list is refused
   before its arity is read), and compiled_methods, every one of them, which
   a test holds Receiver_writes to: every method compiled has an answer for
   what it writes into its receiver. *)
let array_methods = [ "push"; "unshift"; "join"; "slice"; "sort"; "lastIndexOf" ]
let text_methods = Long_lists.append [ "slice"; "charCodeAt"; "indexOf"; "includes" ] String_methods.keys
let compiled_methods = Long_lists.append array_methods (Long_lists.append text_methods Map_forms.method_names)

let array_method_text key =
  Printf.sprintf
    "the method `%s` of an array (W6 lowers push, length and a string[]'s join; Array_methods slice of both ends, unshift and a boolean[]'s lastIndexOf of one value)"
    key

let text_method_text key count =
  Printf.sprintf
    "the string method `%s` of %d arguments (W5 lowers length, slice, charCodeAt, indexOf, includes and indexOfFrom; String_methods trim, toUpperCase, toLowerCase, repeat, padEnd, replaceAll and split)"
    key count

(* [own] is the current function's bindings; a name is its own, a
   top-level value, or (as a callee only) a top-level function. *)
let rec expression facts own ~at (e : expression) =
  match Map_forms.form ~kind_of:(Node_kinds.natural facts) e with
  | Some form -> collection_form facts own ~at e form
  | None -> plain_expression facts own ~at e

(* A Map's or a Set's call or size (Map_forms.form). *)
and collection_form facts own ~at (e : expression) (form : Map_forms.form) =
  let place = match e with Call { position; _ } | Member { position; _ } -> Some position | _ -> at in
  match form with
  | Iterator _ -> refuse "a Map's keys(), values() or entries() anywhere but a for-of's head" place
  | Method c -> (
      (* A Map's get, set, has and delete, a Set's add, has and delete: the
         collection, its key at the key's kind and set's value at the
         values', as Lower_maps takes them. *)
      expression facts own ~at c.receiver;
      if not (is_lowered_kind c.collection) then array_kind_refused (Some c.position);
      expression facts own ~at c.key;
      let key_kind, value_kind = Map_forms.kinds c.collection in
      operand_wanted facts c.key ~wanted:key_kind ~what:"a key that is not of its Map's or Set's key type" (Some c.position);
      match c.value, value_kind with
      | Some v, Some wanted ->
          expression facts own ~at v;
          operand_wanted facts v ~wanted ~what:"a value that is not of its Map's value type" (Some c.position)
      | None, _ | Some _, None -> ())
  | Size receiver -> expression facts own ~at receiver
  | Unwritten_method (("keys" | "values" | "entries") as name) ->
      (* Only a Map's walks are written in place (Map_forms.map_iterator). *)
      refuse (Printf.sprintf "a Set's `%s()` (walk the Set itself: `for (const x of s)`)" name) place
  | Unwritten_method name ->
      refuse
        (Printf.sprintf
           "the Map or Set method `%s` (the lowering writes a Map's get, set, has and delete, a Set's add, has and delete, the size property, and the walks: a Map, its keys(), values() and entries(), and a Set, in a for-of's head)"
           name)
        place

and plain_expression facts own ~at (e : expression) =
  match e with
  | Number _ | Boolean _ -> ()
  | Name (("NaN" | "Infinity"), Global _, _) -> ()
  | Name (name, Global _, position) -> refuse (Printf.sprintf "the global `%s`" name) (Some position)
  | Name (_, Local { binding; _ }, position) ->
      if Program_facts.Binding_table.mem facts.Program_facts.functions binding then
        refuse "a function used as a value" (Some position)
      else if not (Program_facts.Binding_table.mem own binding || Program_facts.Binding_table.mem facts.top_level binding) then
        refuse "a closure over an outer function's variable" (Some position)
      else kind_named facts binding (Some position)
  | Name (_, (Unresolved | Undeclared), position) -> refuse "an undeclared name" (Some position)
  | Unary { operator = Not; operand; _ } -> expression facts own ~at operand
  | Unary { operator = (Negate | Plus) as operator; operand; position } ->
      expression facts own ~at operand;
      numeric_operand facts operand
        ~what:(Printf.sprintf "`%s` of a value that is not a number or an integer" (if operator = Negate then "-" else "+")) (Some position)
  | Unary { operator = Bit_not; operand; position } ->
      expression facts own ~at operand;
      operand_wanted facts operand ~wanted:Integer ~what:"`~` of a value that is not an integer" (Some position)
  | Unary { operator = Type_of; position; _ } -> refuse "`typeof`" (Some position)
  | Binary { operator; left; right; position; _ } -> (
      match binary_name operator with
      | Some name -> refuse name (Some position)
      | None ->
          if Map_forms.is_made left || Map_forms.is_made right then refuse "a Map or a Set made as an operand" (Some position);
          (* A union's tag beside a written tag: the read's receiver, then
             the two numbers (Union_facts.compared_tag_receiver). *)
          let walked side =
            match Union_facts.compared_tag_receiver ~operator ~tag_union:(Node_kinds.tag_read_union facts) left right side with
            | Some receiver -> object_read facts own ~at receiver (Some position)
            | None -> expression facts own ~at side
          in
          walked left;
          walked right;
          if Node_kinds.is_comparison operator && operator <> Strict_equal && operator <> Strict_not_equal
             && Node_kinds.compared facts ~operator left right = Node_kinds.Never_equal then
            refuse "an order compared between values of kinds that are never equal" (Some position);
          let is_boxed side : bool =
            match Node_kinds.natural facts side with
            | Some (Array _ | Object _ | Map _ | Set _) -> true
            | Some (Number | Integer | Boolean | Text) | None -> false
          in
          if (is_boxed left || is_boxed right) && operator <> Strict_equal && operator <> Strict_not_equal then
            refuse "an array, an object, a Map or a Set as an operand of anything but `===` or `!==`" (Some position);
          (* An operator's operands as Lower takes them: a bitwise one's
             integers; an arithmetic one's numbers or integers, but for `+`
             beside a string (Node_kinds.natural's concatenation rule). *)
          let is_text side : bool = Node_kinds.natural facts side = Some Value_kind.Text in
          if Node_kinds.is_bitwise operator then
            List.iter
              (fun side -> operand_wanted facts side ~wanted:Integer ~what:"a bitwise operator of a value that is not an integer" (Some position))
              [ left; right ]
          else if not (Node_kinds.is_comparison operator) && not (operator = Add && (is_text left || is_text right)) then
            List.iter
              (fun side -> numeric_operand facts side ~what:"arithmetic of a value that is not a number or an integer" (Some position))
              [ left; right ])
  | Logical (Nullish, _, _) -> refuse "the operator `??`" at
  | Logical ((And | Or), left, right) ->
      expression facts own ~at left;
      expression facts own ~at right;
      if Node_kinds.natural facts left <> Some Value_kind.Boolean || Node_kinds.natural facts right <> Some Value_kind.Boolean then
        refuse "`&&` or `||` of values that are not booleans" at

  | Conditional (test, yes, no) ->
      List.iter (expression facts own ~at) [ test; yes; no ];
      (* Its arms of one kind, or numbers and integers (Node_kinds.natural's
         either rule). *)
      (match Node_kinds.arm_kind facts yes, Node_kinds.arm_kind facts no with
       | Some a, Some b when not (Value_kind.equal a b) && not (is_numeric a && is_numeric b) ->
           refuse "a conditional whose arms are values of different kinds" at
       | Some k, None when is_bare_number no && not (is_numeric k) -> refuse "a conditional whose arms are values of different kinds" at
       | None, Some k when is_bare_number yes && not (is_numeric k) -> refuse "a conditional whose arms are values of different kinds" at
       | _ -> ())
  (* `new Array(n).fill(v)` (Typing_walk.array_filled): made here when its
     items are scalars, laid out in place (Item_layout); any other is
     refused by name. *)
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; position; _ } -> (
      expression facts own ~at length;
      expression facts own ~at filler;
      match Node_kinds.natural facts e with
      | Some (Value_kind.Array (Number | Whole _ | Boolean)) -> ()
      | _ -> refuse "an array filled with strings, arrays or objects (`new Array<T>(n).fill(v)` of scalars is)" (Some position))
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; position; _ }
    when Program_facts.Binding_table.mem facts.functions binding ->
      arguments_checked facts own ~at:(Some position) arguments;
      (* Each argument at its parameter's kind (JavaScript drops one past
         the parameters; kava's rule holds a missing one). *)
      let f = snd (Program_facts.Binding_table.find facts.functions binding) in
      let kinds = Program_facts.parameter_kinds f in
      if List.length arguments > List.length f.definition.parameters.names then
        refuse "a call with more arguments than its function's parameters" (Some position);
      List.iteri
        (fun i argument ->
          match argument, List.nth_opt kinds i with
          | Single a, Some (Some wanted) ->
              operand_wanted facts a ~wanted ~what:"an argument that is not of its parameter's kind" (Some position)
          | _ -> ())
        arguments
  | Call { callee = Member { receiver = Name ("Math", Global _, _); key; _ }; arguments; position; _ } ->
      (* kava's arity rule holds each method's count of arguments. *)
      if not (List.mem key math_methods) then refuse (Printf.sprintf "`Math.%s`" key) (Some position);
      arguments_checked facts own ~at:(Some position) arguments;
      numeric_arguments facts arguments ~what:(Printf.sprintf "`Math.%s` of a value that is not a number or an integer" key) (Some position)
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; position; _ } ->
      refuse "console.log used as a value" (Some position)
  | Call { callee = Name ((("toNumber" | "toI32" | "toI64" | "wrapI32") as name), (Global _ | Undeclared), _); arguments = [ Single a ]; position; _ } ->
      expression facts own ~at:(Some position) a;
      numeric_operand facts a ~what:(Printf.sprintf "`%s` of a value that is not a number or an integer" name) (Some position)
  | Call { callee = Name ((("divTrunc" | "divFloor") as name), (Global _ | Undeclared), _); arguments = [ Single a; Single b ] as arguments; position; _ } ->
      arguments_checked facts own ~at:(Some position) arguments;
      List.iter (fun side -> operand_wanted facts side ~wanted:Integer ~what:(Printf.sprintf "`%s` of a value that is not an integer" name) (Some position)) [ a; b ]
  | Call { callee = Name ("indexOfFrom", (Global _ | Undeclared), _); arguments = [ Single s; Single sought; Single from ] as arguments; position; _ } ->
      arguments_checked facts own ~at:(Some position) arguments;
      List.iter (fun side -> operand_wanted facts side ~wanted:Text ~what:"`indexOfFrom` of a value that is not a string" (Some position)) [ s; sought ];
      numeric_operand facts from ~what:"`indexOfFrom` from a place that is not a number or an integer" (Some position)
  | Call { position; _ } when Option.is_some (Global_conversions.called e) -> (
      match Global_conversions.called e with
      | Some (Number_of s) ->
          expression facts own ~at:(Some position) s;
          if Node_kinds.natural facts s <> Some Value_kind.Text then refuse "`Number` of anything but a string" (Some position)
      | Some (String_of n) ->
          expression facts own ~at:(Some position) n;
          numeric_operand facts n ~what:"`String` of a value that is not a number or an integer" (Some position)
      | None -> invalid_arg "Lower_refusals: a conversion recognised, then not")
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; position; _ } ->
      (* A page supplies no arguments, nor the imports that read them (Module_imports). *)
      if Program_facts.is_exported facts then refuse "process.argv in a module with exports (a page passes no arguments)" (Some position)
  | Member { receiver = Name ("Math", Global _, _); key = "PI" | "E"; _ } -> ()
  | Call { callee = Member { receiver; key; position = member_at; _ }; arguments; position; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      let item = lowered_items facts receiver ~what:"" (Some member_at) in
      expression facts own ~at receiver;
      (* Typing keeps no answer's shape for a method of an array written
         with no typed place (`["a"].join(",")`): refused until it does. *)
      (match receiver with
       | Array_lit (_, at_bracket)
         when not (Typing_facts.Site_map.mem { operation = Array_literal; position = at_bracket } facts.typing.operation_shapes) ->
           refuse "a method of an array written with no typed place" (Some member_at)
       | _ -> ());
      if not (List.mem key array_methods) then refuse (array_method_text key) (Some member_at);
      (match key, arguments with
       | ("push" | "unshift"), [ Single _ ] -> ()
       | "join", [ Single _ ] when item = Kava_types.Text -> ()
       | "slice", [ Single _; Single _ ] ->
           numeric_arguments facts arguments ~what:"the array method `slice` of a value that is not a number or an integer" (Some member_at)
       | "sort", _ ->
           refuse "a sort used as a value, or one whose comparator is not written at its call (kava sorts in a statement of its own, `xs.sort((a, b) => ...);`)" (Some member_at)
       | "lastIndexOf", [ Single sought ] when item = Kava_types.Boolean ->
           operand_wanted facts sought ~wanted:Value_kind.Boolean ~what:"a boolean[]'s `lastIndexOf` of a value that is not a boolean" (Some member_at)
       | _ -> refuse (array_method_text key) (Some member_at));
      arguments_checked facts own ~at:(Some position) arguments
  | Call { callee = Member { receiver; key; position = member_at; _ }; arguments; position; _ }
    when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      expression facts own ~at receiver;
      let count = List.length arguments in
      if not (List.mem key text_methods) then refuse (text_method_text key count) (Some member_at);
      (match key with
       | "slice" when count = 2 -> ()  (* kava's arity rule asks both ends *)
       | ("charCodeAt" | "indexOf" | "includes") when count = 1 -> ()
       | _ when (match String_methods.arguments_of_key key with Some kinds -> List.length kinds = count | None -> false) -> ()
       | _ -> refuse (text_method_text key count) (Some member_at));
      arguments_checked facts own ~at:(Some position) arguments;
      (* Each argument at the kind Lower takes it: String_methods' by
         arguments_of_key (a number or an integer, or a string); indexOf's
         and includes' a string; slice's ends and charCodeAt's place numbers. *)
      let text_wanted a = operand_wanted facts a ~wanted:Value_kind.Text ~what:(Printf.sprintf "`%s` of a value that is not a string" key) (Some member_at) in
      let numbers_wanted given = numeric_arguments facts given ~what:(Printf.sprintf "the string method `%s` of a value that is not a number or an integer" key) (Some member_at) in
      (match String_methods.arguments_of_key key with
       | Some kinds ->
           List.iter2
             (fun argument (kind : String_methods.argument) ->
               match argument, kind with
               | Single a, Text_argument -> text_wanted a
               | Single _, Number_argument -> numbers_wanted [ argument ]
               | Spread _, _ -> ())
             arguments kinds
       | None when key = "indexOf" || key = "includes" ->
           List.iter (function Single a -> text_wanted a | Spread _ -> ()) arguments
       | None -> numbers_wanted arguments)
  | Call { position; _ } ->
      refuse "a call of anything but a top-level function, Math's methods, toNumber, toI32, toI64, wrapI32, divTrunc, divFloor, indexOfFrom, Number or String of one value, or a string's methods" (Some position)
  | Text _ -> ()
  | Template (_, expressions, _) -> List.iter (expression facts own ~at) expressions
  | Member { receiver; key = "length"; position; _ } -> (
      match Node_kinds.natural facts receiver with
      | Some Value_kind.Text -> expression facts own ~at receiver
      | Some (Value_kind.Array _) ->
          ignore (lowered_items facts receiver ~what:"" (Some position));
          expression facts own ~at receiver
      | Some (Value_kind.Object _) -> object_read facts own ~at receiver (Some position)
      | _ -> refuse "a property read" (Some position))
  | Array_lit (items, position) ->
      (match Node_kinds.natural facts e with
       | Some _ -> ignore (lowered_items facts e ~what:"" (Some position))
       | None when items = [] -> refuse "an empty `[]` with no type kava proves" (Some position)
       | None -> refuse "an array written with no typed place" (Some position));
      List.iter
        (function
          | Single item -> expression facts own ~at:(Some position) item
          | Spread (operand, p) ->
              (* A spread of an array of the literal's own kind (Array_methods' extended). *)
              expression facts own ~at:(Some p) operand;
              if Node_kinds.natural facts operand <> Node_kinds.natural facts e then
                refuse "a spread in an array of anything but an array of the literal's own type" (Some p))
        items
  | Index { receiver; key; position; _ } ->
      ignore (lowered_items facts receiver ~what:"an index read of anything but an array" (Some position));
      expression facts own ~at receiver;
      expression facts own ~at key
  | Assign { target = To_index { receiver; key; position = bracket_at; _ }; operator = Set; value; _ } ->
      item_stored facts own ~at ~receiver ~key ~value ~bracket_at
  | Null | Undefined -> refuse "null or undefined" at
  | Object_lit (parts, _) ->
      List.iter
        (function
          | Field { value; _ } -> expression facts own ~at value
          | Object_spread (_, p) -> refuse "a spread in an object" (Some p))
        parts
  | Member { key = "tag"; position; _ } when Node_kinds.tag_read_union facts e <> None ->
      refuse Union_facts.tag_read_refusal (Some position)
  | Member { receiver; position; _ } when (match Node_kinds.natural facts receiver with Some (Object _) -> true | _ -> false) ->
      object_read facts own ~at receiver (Some position)
  | Assign { target = To_member (receiver, _); operator = Set; value; position; _ } ->
      object_read facts own ~at receiver (Some position);
      expression facts own ~at value
  | Update { target = To_member (receiver, _); position; _ } -> object_read facts own ~at receiver (Some position)
  | Assign { position; _ } | Update { position; _ } -> refuse "an assignment used as a value" (Some position)
  | Member { position; _ } | Optional_member { position; _ } -> refuse "a property read" (Some position)
  | Optional_index { position; _ } -> refuse "an optional index read" (Some position)
  | Optional_call { position; _ } -> refuse "an optional call" (Some position)
  | Chain _ -> refuse "an optional chain" at
  | Function f -> refuse "a function value (closures come later)" (Some f.position)
  | Destructure (_, _, position) -> refuse "a destructuring" (Some position)
  (* `new Map()` takes its typed place's kind (typing keeps none at the
     `new`): a declaration's (kind_named), a parameter's, a result's
     (operand_wanted), a field's, an item's or a Map's value's; any other
     place is refused where it is met. *)
  | New _ when Map_forms.is_made e -> ()
  | New (_, _, position) when Map_forms.is_made_with_source e -> refuse "a Map or a Set made from items (`new Set(xs)`)" (Some position)
  | New (_, _, position) -> refuse "`new` (classes come at W9)" (Some position)
  | Instance _ -> refuse "a class instance (classes come at W9)" at
  | Instance_of (_, _, _, position) -> refuse "`instanceof`" (Some position)

(* `o.k`'s object: one whose kind the lowering knows. *)
and object_read facts own ~at receiver position =
  expression facts own ~at receiver;
  match Node_kinds.natural facts receiver with
  | Some (Object _ as kind) -> if not (is_lowered_kind kind) then array_kind_refused ~kind position
  | _ -> refuse "a property read" position

(* `a[i] = v`: the array, its index and the value, each walked. *)
and item_stored facts own ~at ~receiver ~key ~value ~bracket_at =
  ignore (lowered_items facts receiver ~what:"an item stored into anything but an array" (Some bracket_at));
  expression facts own ~at receiver;
  expression facts own ~at key;
  expression facts own ~at value

and numeric_arguments facts arguments ~what position =
  List.iter (function Single a -> numeric_operand facts a ~what position | Spread _ -> ()) arguments

and arguments_checked facts own ~at arguments =
  List.iter
    (function
      | Single e -> expression facts own ~at e
      | Spread (_, position) -> refuse "a spread argument" (Some position))
    arguments

(* An expression in a statement's place: also an assignment or a step of a
   name, and console.log. *)
let statement_expression facts own ~at (e : expression) =
  match e with
  | Assign { target = To_name (_, Local { binding; _ }, _) as target; operator; value; position; _ } -> (
      (match target with
       | To_name (name, slot, p) -> expression facts own ~at (Name (name, slot, p))
       | _ -> ());
      ignore binding;
      match operator with
      | Set -> expression facts own ~at value
      | Combine op when binary_name op = None && not (Node_kinds.is_comparison op) -> expression facts own ~at value
      | Combine _ | Logically _ -> refuse "this compound assignment" (Some position))
  | Assign { target = To_index { receiver; key; position = bracket_at; _ }; operator = Set; value; _ } ->
      item_stored facts own ~at ~receiver ~key ~value ~bracket_at
  | Assign { target = To_member (receiver, _); operator; value; position; _ } -> (
      object_read facts own ~at receiver (Some position);
      match operator with
      | Set -> expression facts own ~at value
      | Combine op when binary_name op = None && not (Node_kinds.is_comparison op) -> expression facts own ~at value
      | Combine _ | Logically _ -> refuse "this compound assignment" (Some position))
  | Assign { position; _ } -> refuse "a compound assignment to an item" (Some position)
  | Update { target = To_name (name, slot, p); _ } -> expression facts own ~at (Name (name, slot, p))
  | Update { target = To_member (receiver, _); position; _ } -> object_read facts own ~at receiver (Some position)
  | Update { position; _ } -> refuse "a step of an item" (Some position)
  | Call { callee = Member { receiver; key = "sort"; position = member_at; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ }
    when Program_facts.is_comparator facts binding -> (
      expression facts own ~at receiver;
      (* Sort_runtime moves 8-byte items: every array's but a boolean[]'s. *)
      match Node_kinds.natural facts receiver with
      | Some (Array item as kind) when is_lowered_kind kind && item <> Kava_types.Boolean -> ()
      | _ -> refuse "a sort of anything but an array of numbers, integers, strings, arrays or objects" (Some member_at))
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; position; _ } ->
      List.iter
        (function
          | Single (Text _) -> ()
          | Single e ->
              expression facts own ~at:(Some position) e;
              (match Node_kinds.natural facts e with
               | Some (Array _) -> refuse "printing an array" (Some position)
               | Some (Object _) -> refuse "printing an object" (Some position)
               | Some (Map _ | Set _) -> refuse "printing a Map or a Set" (Some position)
               | None when Map_forms.is_made e -> refuse "printing a Map or a Set" (Some position)
               | _ -> ())
          | Spread (_, p) -> refuse "a spread argument" (Some p))
        arguments
  | New (_, _, position) when Map_forms.is_made e -> refuse "a Map or a Set made and dropped" (Some position)
  | _ -> expression facts own ~at e


let rec statement facts own ~result ~top ~at (s : statement) =
  match s with
  | For_of ({ iterable; _ } as loop) -> (
      match Map_forms.walked ~kind_of:(Node_kinds.natural facts) iterable with
      | Some (walk, collection) -> collection_walk facts own ~result ~at loop walk collection
      | None -> plain_statement facts own ~result ~top ~at s)
  | _ -> plain_statement facts own ~result ~top ~at s

(* A Map's keys, values or entries, a Set's items, walked in place
   (Lower_maps): the collection walked once, its names its key's and
   value's kinds. *)
and collection_walk facts own ~result ~at ({ pattern; body; position; _ } : for_of_loop) (walk : Map_forms.walk) collection =
      expression facts own ~at collection;
      (match Node_kinds.natural facts collection with
       | Some kind when is_lowered_kind kind -> ()
       | _ -> array_kind_refused (Some position));
      let name_kind (t : Map_forms.target) =
        match t.slot with
        | Local { binding; _ } -> kind_named facts binding (Some t.at)
        | _ -> refuse "a for-of over a Map or a Set into anything but its own names" (Some position)
      in
      (match walk, Map_forms.named pattern, Map_forms.entry_targets pattern with
       | (Keys | Values | Items), Some t, _ -> name_kind t
       | Entries, _, Some (k, v) -> name_kind k; name_kind v
       | Entries, Some _, _ -> refuse "a Map's entry walked into one name (write `[key, value]`)" (Some position)
       | _ -> refuse "a for-of over a Map or a Set into a pattern of anything but its names" (Some position));
      statement facts own ~result ~top:false ~at body

and plain_statement facts own ~result ~top ~at (s : statement) =
  match s with
  | Expression e -> statement_expression facts own ~at e
  | Declare (Self_name, _) -> refuse "a function's own name" at
  | Declare ((Let | Const), declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (name, Local _, position)), Some (Array_lit ([], _) as init)
            when Node_kinds.natural facts init = None ->
              (* The wasm design's 3.5 (b): the language decides what is typed,
                 and an empty `[]` with no typed place has no item type. *)
              refuse (Printf.sprintf "`%s` has no type kava proves: type it (`%s: T[]`, T the type its items hold)" name name)
                (Some position)
          | Leaf (To_name (name, Local { binding; _ }, position)), Some init
            when Map_forms.is_made init && Program_facts.binding_kind facts binding = None ->
              (* As an empty `[]`'s: the language decides what is typed. *)
              refuse (Printf.sprintf "`%s` has no type kava proves: type it (`%s: Map<K, V>` or `%s: Set<T>`)" name name name)
                (Some position)
          | Leaf (To_name (_, Local { binding; _ }, position)), Some init ->
              expression facts own ~at:(Some position) init;
              kind_named facts binding (Some position)
          | Leaf (To_name _), None -> refuse "a declaration with no value" (Some d.position)
          | _ -> refuse "a destructuring" (Some d.position))
        declarators
  | Function_declaration { definition; slot } ->
      if not top then refuse "a function declared inside a function" (Some definition.position)
      else begin
        (match slot with
         | Local { binding; _ } when Program_facts.is_comparator facts binding -> comparator_checked facts definition
         | _ -> ());
        function_checked facts definition
      end
  | If (test, yes, no) ->
      expression facts own ~at test;
      statement facts own ~result ~top:false ~at yes;
      statement facts own ~result ~top:false ~at no
  | While { test; body; labels; _ } ->
      ignore labels;
      expression facts own ~at test;
      statement facts own ~result ~top:false ~at body
  | For { labels; init; test; update; body; _ } ->
      ignore labels;
      statement facts own ~result ~top:false ~at init;
      Option.iter (expression facts own ~at) test;
      Option.iter (statement_expression facts own ~at) update;
      statement facts own ~result ~top:false ~at body
  | Block_statement { statements; _ } -> List.iter (statement facts own ~result ~top:false ~at) statements
  (* A value returned at its function's result kind, as Lower returns it;
     a function with no result type returns none (`function f() { return 1;
     }` is untyped code kava leaves to JavaScript). *)
  | Return Undefined -> if result <> None then refuse "a `return` with no value from a function with a result type" at
  | Return e -> (
      expression facts own ~at e;
      match result with
      | Some wanted -> operand_wanted facts e ~wanted ~what:"a returned value that is not of its function's result kind" at
      | None -> refuse "a value returned from a function with no result type" at)
  | Break None | Continue None | Empty -> ()
  | Break (Some _) | Continue (Some _) -> ()
  | Labelled _ -> refuse "a label on a statement that is not a loop" at
  | For_of { pattern = Leaf (To_name (_, Local { binding; _ }, name_at)); iterable; body; _ }
    when Node_kinds.natural facts iterable = Some Value_kind.Text ->
      expression facts own ~at iterable;
      kind_named facts binding (Some name_at);
      statement facts own ~result ~top:false ~at body
  | For_of { pattern = Leaf (To_name (_, Local { binding; _ }, name_at)); iterable; body; position; _ }
    when (match Node_kinds.natural facts iterable with Some (Array _) -> true | _ -> false) ->
      ignore (lowered_items facts iterable ~what:"" (Some position));
      expression facts own ~at iterable;
      kind_named facts binding (Some name_at);
      statement facts own ~result ~top:false ~at body
  | For_of { position; _ } -> refuse "a for-of of anything but a string or an array into a name" (Some position)
  | Switch { discriminant; cases; _ } ->
      expression facts own ~at discriminant;
      List.iter
        (fun (case : case) ->
          Option.iter (expression facts own ~at) case.test;
          List.iter (statement facts own ~result ~top:false ~at) case.statements)
        cases
  | Throw (_, position) -> refuse "throw" (Some position)
  | Try _ -> refuse "try" at

and function_checked facts (f : declared_function) =
  let at = Some f.position in
  if f.form <> Ordinary then refuse "a method or a class's function" at;
  (match f.parameters.binding with Plain -> () | Patterned _ -> refuse "a patterned parameter" at);
  let own = Program_facts.Binding_table.create 16 in
  List.iteri (fun i _ -> Program_facts.Binding_table.replace own (Binding.nth f.base i) ()) f.parameters.names;
  Program_facts.Binding_table.iter
    (fun binding _ -> Program_facts.Binding_table.replace own binding ())
    (let t = Program_facts.Binding_table.create 16 in
     List.iter (Program_facts.statement_declarations t) f.statements;
     t);
  List.iteri
    (fun i (p : parameter_name) -> kind_named facts (Binding.nth f.base i) (Some p.position))
    f.parameters.names;
  let result =
    match Typing_facts.Function_map.find_opt f.number facts.typing.signatures with
    | Some { result = Value shape; _ } -> Value_kind.of_shape shape
    | _ -> None
  in
  List.iter (statement facts own ~result ~top:false ~at) f.statements;
  if f.captures then refuse "a function a closure captures" at

(* A sort's comparator, and every function it calls, held to reading (the
   comparators' allow-list): it reads its two items, its own locals and
   top-level numbers, integers, booleans and strings, calls the program's
   functions (each held the same), Math's methods, the conversions and a
   string's charCodeAt, indexOf and includes, and writes only its own
   locals; every form is listed, and each other one is refused by name.
   So a comparator neither prints, allocates, sorts, writes
   anything another call could read, nor names the array being sorted (a
   variable of the function around the sort, or a top-level array or
   record): the order of its calls is never seen but through its answers
   and its traps. Each comparator's own bindings are its own table, built
   as function_checked builds one. Every other form is left to the walk
   of each function, which refuses it by its own name. *)
and comparator_checked facts (comparator : declared_function) =
  let refused what position =
    refuse
      (Printf.sprintf
         "a sort's comparator that %s (a comparator, and each function it calls, reads its two items, its own locals and top-level numbers, integers, booleans and strings, and writes only its own locals)"
         what)
      position
  in
  let visited = Program_facts.Binding_table.create 8 in
  let rec function_read (f : declared_function) =
    let own = Program_facts.Binding_table.create 16 in
    Program_facts.function_declarations own f;
    let is_own binding : bool = Program_facts.Binding_table.mem own binding in
    let is_text e : bool = Node_kinds.natural facts e = Some Value_kind.Text in
    let rec expression (e : expression) =
      match e with
      | Name (name, Local { binding; _ }, position) ->
          if is_own binding then ()
          else if Program_facts.Binding_table.mem facts.top_level binding then (
            match Program_facts.binding_kind facts binding with
            | Some (Array _ | Object _) -> refused (Printf.sprintf "names the top-level array or record `%s`" name) (Some position)
            | _ -> ())
          else if Program_facts.Binding_table.mem facts.functions binding then refused "uses a function as a value" (Some position)
          else refused "names a variable outside it (a local of the function, block or loop around its sort)" (Some position)
      | Name (("NaN" | "Infinity"), Global _, _) -> ()
      | Name (name, (Global _ | Unresolved | Undeclared), position) -> refused (Printf.sprintf "names the global `%s`" name) (Some position)
      | Number _ | Boolean _ | Text _ -> ()
      | Member { receiver = Name ("Math", Global _, _); key = "PI" | "E"; _ } -> ()
      | Binary { operator = Add; left; right; position; _ } when is_text left || is_text right -> refused "joins strings (it allocates)" (Some position)
      | Unary { operand; _ } -> expression operand
      | Binary { left; right; _ } | Logical (_, left, right) -> expression left; expression right
      | Conditional (test, yes, no) -> expression test; expression yes; expression no
      | Member { receiver; _ } -> expression receiver
      | Index { receiver; key; _ } -> expression receiver; expression key
      | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when Program_facts.Binding_table.mem facts.functions binding ->
          arguments_read arguments;
          if not (Program_facts.Binding_table.mem visited binding) then begin
            Program_facts.Binding_table.replace visited binding ();
            function_read (snd (Program_facts.Binding_table.find facts.functions binding)).definition
          end
      | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; position; _ } -> refused "prints" (Some position)
      | Call { callee = Member { key = "sort"; _ }; position; _ } -> refused "sorts" (Some position)
      | Call { callee = Member { receiver = Name ("Math", Global _, _); _ }; arguments; _ }
      | Call { callee = Name (("toNumber" | "toI32" | "toI64" | "wrapI32" | "divTrunc" | "divFloor" | "indexOfFrom"), (Global _ | Undeclared), _); arguments; _ } ->
          arguments_read arguments
      | Call { callee = Member { receiver; key = "charCodeAt" | "indexOf" | "includes"; _ }; arguments; _ } when is_text receiver ->
          expression receiver;
          arguments_read arguments
      | Call { position; _ } ->
          refused "calls something but the program's functions, Math's methods, the conversions and a string's charCodeAt, indexOf and includes" (Some position)
      | Template (_, _, position :: _) -> refused "writes a template (it allocates)" (Some position)
      | Template (_, _, []) -> refused "writes a template (it allocates)" (Some f.position)
      | Array_lit (_, position) -> refused "writes an array (it allocates)" (Some position)
      | Object_lit (_, position) -> refused "writes an object (it allocates)" (Some position)
      | Assign { target = To_name (_, Local { binding; _ }, _); value; position; operator; _ } when is_own binding ->
          if operator = Combine Add && Program_facts.binding_kind facts binding = Some Value_kind.Text then
            refused "joins strings (it allocates)" (Some position);
          expression value
      | Update { target = To_name (_, Local { binding; _ }, _); _ } when is_own binding -> ()
      | Assign { position; _ } | Update { position; _ } -> refused "writes something but its own locals" (Some position)
      | New (_, _, position) -> refused "calls `new` (it allocates)" (Some position)
      | Function definition -> refused "writes a function" (Some definition.position)
      | Null | Undefined -> refused "reads null or undefined" (Some f.position)
      | Optional_member { position; _ } | Optional_index { position; _ } | Optional_call { position; _ } -> refused "reads an optional form" (Some position)
      | Chain _ -> refused "reads an optional chain" (Some f.position)
      | Destructure (_, _, position) -> refused "destructures" (Some position)
      | Instance _ | Instance_of _ -> refused "reads a class's instance" (Some f.position)
    and arguments_read arguments = List.iter (function Single e | Spread (e, _) -> expression e) arguments in
    let rec statement (s : statement) =
      match s with
      | Expression e | Return e -> expression e
      | Declare (_, declarators) -> List.iter (fun (d : declarator) -> Option.iter expression d.init) declarators
      | If (test, yes, no) -> expression test; statement yes; statement no
      | While { test; body; _ } -> expression test; statement body
      | For { init; test; update; body; _ } -> statement init; Option.iter expression test; Option.iter expression update; statement body
      | For_of { position; _ } -> refused "walks with for-of (a string's walk allocates each character)" (Some position)
      | Block_statement { statements; _ } -> List.iter statement statements
      | Labelled (_, inner) -> statement inner
      | Switch { discriminant; cases; _ } ->
          expression discriminant;
          List.iter (fun (case : case) -> Option.iter expression case.test; List.iter statement case.statements) cases
      | Function_declaration { definition; _ } -> refused "declares a function" (Some definition.position)
      | Throw (_, position) -> refused "throws" (Some position)
      | Try _ -> refused "tries" (Some f.position)
      | Break _ | Continue _ | Empty -> ()
    in
    List.iter statement f.statements
  in
  function_read comparator

(* A trap kind Lower_traps doesn't check yet, by name. No text here can be
   reached today: each kind's operation is refused earlier, by its own form
   (a Map's `get` as a call, `**` as an operator, Math.abs of an integer as
   Math of an integer), and the walk's refusals come before the
   traps'. They stay as the allow-list's other side, for when those forms
   are lowered. *)
let trap_named (trap : Trap.t) =
  match trap.operation with
  | Integer_trap (Powered, _) -> "an integer's `**` and its trap"
  | Integer_trap ((Overflow | Remainder | Negated | Compound _ | Stepped _ | Converted | Divided | Floored | Wrapped | Absolute), _)
  | Item_trap (Indexed | Stored | Missing) | Made_length | Kept _ ->
      "a trap the lowering checks (a bug in Lower_traps.is_lowered)"

(* The program's first refusal in written order, then its first trap of
   a kind Lower_traps doesn't check yet (Lower_traps.is_lowered, the one
   allow-list); or Ok. *)
let check (facts : Program_facts.t) (program : program) (traps : Trap.t list) : (unit, refusal) result =
  match
    let own = Program_facts.Binding_table.create 16 in
    List.iter (Program_facts.statement_declarations own) program.statements;
    let own = Program_facts.Binding_table.(let t = create 16 in iter (fun b _ -> replace t b ()) own; t) in
    List.iter (statement facts own ~result:None ~top:true ~at:None) program.statements;
    match List.find_opt (fun (trap : Trap.t) -> not (Lower_traps.is_lowered trap.operation)) traps with
    | Some trap -> refuse (trap_named trap) (Some trap.position)
    | None -> ()
  with
  | () -> Ok ()
  | exception Refused r -> Error r
