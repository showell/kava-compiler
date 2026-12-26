open Ast

type held = Static of Classes.t | Dynamic

type local = {
  local : int;
  name : string;
  cls : held option;
}

type temporary = Temporary of int [@@unboxed]

type hold = Hold of int [@@unboxed]

type kept = Given_to_its_place | Until_statement_end of temporary | Until_scope_end of hold

type counted = { shares : bool; kept : kept }

type old_text = Old_kept | Old_dropped

type append = In_place | Joined of { old_held : bool; old : old_text }

type exit = Break_to of int | Continue_to of int

type key = Ast.expression

type parameter = { parameter_class : held; parameter_at : Source_position.t; written : bool }

type func = {
  func : int;
  name : string;
  parameters : parameter list;
  result : held option;
  size : int;
  recursive : bool;
  defined_at : Source_position.t;
}

type call_site = { site : int; callee : func; loops : int; site_at : Source_position.t }

type passing = Literal_argument | Local_argument of { local : local; aliasable : bool } | Evaluated_argument

type limit = Constant_limit of int64 | Local_limit of local | Length_limit of local

type span = { span_id : int; index : local; limit : limit; arrays : local list; span_at : Source_position.t }

type proved_access = { span_id : int; proved_array : local }

type check = Proved_safe | Written | Divisor_tested of Trap_census.division_tests | Kept

type trapped = { trap : Trap.t; check : check; message : Trap_texts.messages }

type 'form node = { form : 'form; key : key; position : Source_position.t option }

type 'run part = { run : 'run; then_dropped : temporary list }

type integer = integer_form node

and number = number_form node

and boolean = boolean_form node

and text = text_form node

and array = array_form node

and effect = effect_form node

and dynamic = dynamic_form node

and value = Integer of integer | Number of number | Boolean of boolean | Text of text | Array of array | Effect of effect | Dynamic of dynamic

and 'form common =
  | Read of local
  | Call of { site : call_site; arguments : value list; passing : passing list }
  | Item of { array : array; index : integer; trapped : trapped option; proved : proved_access option }
  | Conditional of { test : boolean; arms : 'form arms }

and 'form arms = Selectable of 'form node * 'form node | Branched of 'form node part * 'form node part

and integer_form =
  | Integer_constant of int64
  | Integer_common of integer_form common
  | Negated of { value : integer; trapped : trapped option }
  | Bit_not of integer
  | Arithmetic of { operator : Operators.binary_operator; left : integer; right : integer; trapped : trapped option }
  | Text_length of text
  | Array_length of array
  | Pushed of { array : array; value : value }
  | Divided of { floored : bool; left : integer; right : integer; at : Source_position.t; trapped : trapped }
  | Wrapped of { value : integer; at : Source_position.t; trapped : trapped option }
  | Number_wrapped of { value : number; at : Source_position.t; trapped : trapped option }
  | Converted of { width : Kava_integers.integer_type; source : convertible; at : Source_position.t; trapped : trapped option }
  | Integer_math of { math : Ast.math_function; arguments : integer list; trapped : trapped option }

and convertible = Integer_source of integer | Number_source of number

and number_form =
  | Number_constant of float
  | Number_common of number_form common
  | Widened of integer
  | Number_negated of number
  | Number_arithmetic of Operators.binary_operator * number * number
  | To_number of { value : number; at : Source_position.t; trapped : trapped option }
  | Text_read of text
  | Number_of_dynamic of dynamic
  | Number_narrowed of narrowed
  | Number_math of { math : Ast.math_function; arguments : number list }

and boolean_form =
  | Boolean_constant of bool
  | Boolean_common of boolean_form common
  | Not of boolean
  | Integer_truth of integer
  | Number_truth of number
  | Text_truth of text
  | Compared of compared
  | Dynamic_truth of dynamic
  | Boolean_narrowed of narrowed
  | Logical of { operator : Operators.logical_operator; left : boolean; right : boolean part }

and compared =
  | Integers_compared of Operators.binary_operator * integer * integer
  | Booleans_equal of { equal : bool; left : boolean; right : boolean }
  | Texts_compared of Operators.binary_operator * text * text
  | Numbers_compared of Operators.binary_operator * number * number
  | Never_equal of { unequal : bool; left : value; right : value }
  | Dynamics_compared of Operators.binary_operator * dynamic * dynamic

and text_form =
  | Constant_text of string
  | Text_common of text_form common
  | Counted of counted * text
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_slice of { text : text; from : slice_end; upto : slice_end }
  | Joined_items of { array : array; separator : text }
  | Type_text of dynamic
  | Text_narrowed of narrowed

and slice_end = Literal_end of int64 | Integer_end of integer

and piece = Text_piece of text | Made of made

and made = Of_integer of integer | Of_boolean of boolean | Of_number of number | Of_dynamic of dynamic

and narrowed = { value : dynamic; trapped : trapped }

and array_form = { items : Classes.t; made : array_made }

and array_made = Array_common of array_form common | Array_literal of value list | Program_arguments

and effect_form = Effect_call of { site : call_site; arguments : value list; passing : passing list }

and dynamic_form =
  | Boxed of value
  | Dynamic_common of dynamic_form common
  | Undefined_value
  | Null_value
  | Dynamic_unary of Operators.unary_operator * dynamic
  | Dynamic_binary of Operators.binary_operator * dynamic * dynamic
  | Dynamic_logical of { operator : Operators.logical_operator; left : dynamic; right : dynamic part }

type write =
  | Assigned of { place : local; value : value }
  | Stored of { array : array; index : integer; value : value; old : old_text; trapped : trapped option; proved : proved_access option }
  | Integer_compound of { place : local; operator : Operators.binary_operator; value : integer; trapped : trapped option }
  | Number_compound of { place : local; operator : Operators.binary_operator; value : number }
  | Dynamic_compound of { place : local; operator : Operators.binary_operator; value : dynamic }
  | Integer_step of { place : local; step : Operators.step; trapped : trapped option }
  | Number_step of { place : local; step : Operators.step }
  | Dynamic_step of { place : local; step : Operators.step }

type 'form case_test = Equal_to of 'form node part | Never_equal_to of value part

type statement =
  | Run of value part
  | Print of text part
  | Print_dynamic of dynamic part
  | Write of { write : write part; position : Source_position.t }
  | Declare of { local : local; value : value part; held : hold option; position : Source_position.t }
  | Text_write of { place : local; value : text part; old : old_text; position : Source_position.t }
  | Text_append of { place : local; right : piece; then_dropped : temporary list; append : append; position : Source_position.t }
  | If of { test : boolean part; yes : block; no : block }
  | Loop of { test_first : boolean part option; body : block; update : statement list; test_after : boolean part option; labels : int list; span : span option }
  | Items of { array : array part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { switched : switched; discriminant_held : hold option }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : value part option; releases : hold list }

and switched = Integer_switch of integer part * integer_form case list | Text_switch of text part * text_form case list

and 'form case = { test : 'form case_test option; body : block }

and block = { statements : statement list; holds : hold list }

type function_body = { signature : func; parameters : local list; held_parameters : (local * hold) list; body : block; calls : call_site list }

type program = { functions : function_body list; entry : block; entry_size : int; entry_calls : call_site list; globals : local list; traps : Trap.t list }

let refuse what position = Facts_refusal.refuse ?at:position what

let rec number_shaped facts (e : Ast.expression) : bool =
  match Node_kinds.natural facts e with
  | Some Value_kind.Number -> true
  | Some _ -> false
  | None -> (
      match e with
      | Number _ -> true
      | Unary { operator = Negate | Plus; operand; _ } -> numeric_shaped facts operand
      | Binary { operator = Add | Subtract | Multiply | Divide; left; right; _ } -> numeric_shaped facts left && numeric_shaped facts right
      | Conditional (_, yes, no) -> numeric_shaped facts yes && numeric_shaped facts no
      | _ -> false)

and numeric_shaped facts (e : Ast.expression) : bool = Node_kinds.natural facts e = Some Value_kind.Integer || number_shaped facts e

type breakable = { labels : int list; is_loop : bool; depth : int }

type builder = {
  facts : Program_facts.t;
  funcs : func Program_facts.Binding_table.t;
  graph : Call_graph.t;
  sites : call_site Program_facts.Node_table.t;
  locals : local Program_facts.Binding_table.t;
  counts : String_counts.t;
  census : Trap_census.census;
  mutable next : int;
  mutable spans : int;
  mutable span_accesses : (Loop_spans.access * proved_access) list;
  mutable temporaries : temporary list;
  mutable blocks : hold list ref list;
  mutable breakables : breakable list;
  mutable returns : held option;
  mutable untyped_code : bool;
}

let fresh b =
  b.next <- b.next + 1;
  b.next

let proved_check (census : Trap_census.census) (trap : Trap.t) operator : check =
  match trap.operation with
  | Trap.Kept _ | Trap.Integer_trap (Trap.Wrapped, _) -> Kept
  | Trap.Integer_trap ((Trap.Divided | Trap.Floored), _) ->
      if Trap_census.is_written census trap None then Divisor_tested (Trap_census.division_tests census trap) else Proved_safe
  | _ -> if Trap_census.is_written census trap operator then Written else Proved_safe

let trapped_at b ?operator (at : Source_position.t option) is_wanted : trapped option =
  Option.bind at (fun at ->
      Option.map (fun (trap : Trap.t) -> { trap; check = proved_check b.census trap operator; message = b.census.messages trap }) (Trap_census.found b.census at ~is_wanted))

let is_integer_trap wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (o, _) -> wanted o | _ -> false
let is_kept_trap (operation : Trap.operation) : bool = match operation with Trap.Kept _ -> true | _ -> false

let is_bitwise (operator : Operators.binary_operator) : bool =
  match operator with Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true | _ -> false

let held_in_block b h =
  match b.blocks with
  | holds :: _ -> holds := h :: !holds
  | [] -> refuse "a value held outside every block" None

let local b name binding : local =
  match Program_facts.Binding_table.find_opt b.locals binding with
  | Some l -> l
  | None ->
      let cls : held option =
        match Option.bind (Program_facts.binding_shape b.facts binding) Classes.of_shape with
        | Some c -> Some (Static c)
        | None -> if Program_facts.binding_unknown b.facts binding <> None then Some Dynamic else None
      in
      let l = { local = Program_facts.Binding_table.length b.locals; name; cls } in
      Program_facts.Binding_table.replace b.locals binding l;
      l

let declared_local b binding : local =
  match Program_facts.Binding_table.find_opt b.locals binding with Some l -> l | None -> failwith "kava bug: a proved loop's local, never declared"

(* debt q279: loop_span converts Loop_spans' AST limit; Loop_spans returns the typed limit once wasm reads the tree (q282) *)
let loop_span b (s : Ast.statement) : span option * (Loop_spans.access * proved_access) list =
  match Loop_spans.of_loop ~lays_out:(fun shape -> Classes.of_shape shape <> None) b.facts s with
  | None -> (None, [])
  | Some plan ->
      let limit =
        match plan.limit with
        | Number (f, _, _) -> Constant_limit (Int64.of_float f)
        | Name (_, Local { binding; _ }, _) -> (
            match Option.bind (Constant_bindings.top_constant b.facts.constant_bindings binding) Constant_bindings.number with
            | Some (_, value) -> Constant_limit (Int64.of_float value)
            | None -> Local_limit (declared_local b binding))
        | Member { receiver = Name (_, Local { binding; _ }, _); key = "length"; _ } -> Length_limit (declared_local b binding)
        | _ -> failwith "kava bug: a proved loop's limit of another form"
      in
      let span_at = match snd (Ast_places.statement_form s) with Some p -> p | None -> failwith "kava bug: a proved loop with no place" in
      b.spans <- b.spans + 1;
      let span_id = b.spans in
      let span = { span_id; index = declared_local b plan.index; limit; arrays = Long_lists.map (declared_local b) plan.arrays; span_at } in
      (Some span, Long_lists.map (fun (access, a) -> (access, { span_id; proved_array = declared_local b a })) plan.accesses)

let proved_in_span b (a : Loop_spans.access) : proved_access option = List.find_map (fun (access, p) -> if Loop_spans.same_access access a then Some p else None) b.span_accesses

let is_text_binding b binding : bool = Program_facts.binding_kind b.facts binding = Some Value_kind.Text

let is_text_array b (receiver : Ast.expression) : bool = Node_kinds.natural b.facts receiver = Some (Value_kind.Array Kava_types.Text)

let counting b (action : String_counts.action) : counted option =
  let temporary () =
    let t = Temporary (fresh b) in
    b.temporaries <- t :: b.temporaries;
    Until_statement_end t
  in
  let scope_hold () =
    let h = Hold (fresh b) in
    held_in_block b h;
    Until_scope_end h
  in
  match action with
  | Nothing -> None
  | Share -> Some { shares = true; kept = Given_to_its_place }
  | Drop_after -> Some { shares = false; kept = temporary () }
  | Share_drop_after -> Some { shares = true; kept = temporary () }
  | Held -> Some { shares = false; kept = scope_hold () }
  | Share_held -> Some { shares = true; kept = scope_hold () }

type class_ = Integer_class | Number_class | Boolean_class | Text_class | Array_class of Classes.t | Effect_class | Dynamic_class

let of_kind (k : Value_kind.t option) : class_ option =
  match k with
  | Some Value_kind.Integer -> Some Integer_class
  | Some Value_kind.Number -> Some Number_class
  | Some Value_kind.Boolean -> Some Boolean_class
  | Some Value_kind.Text -> Some Text_class
  | Some (Value_kind.Array items) -> Option.map (fun c -> Array_class c) (Classes.of_shape items)
  | Some _ | None -> None

let global_functions = [ "Number"; "to_number"; "to_i32"; "to_i64"; "div_trunc"; "div_floor"; "to_i32_wrapped" ]

let builtin_built (e : Ast.expression) =
  match e with
  | Call { callee = Name (math_name, (Global _ | Undeclared), _); _ } when Builtin_table.is_math_function math_name -> ()
  | Call { callee = Member { receiver = Name (_, (Global _ | Undeclared), _); position = at; _ } as callee; _ } -> refuse (Expression_text.callee_text callee) (Some at)
  | Call { callee = Name (name, (Global _ | Undeclared), at) as callee; _ } when name <> "print_line" && not (List.mem name global_functions) ->
      refuse (Expression_text.callee_text callee) (Some at)
  | _ -> ()

let is_dynamic_local b binding : bool =
  match Program_facts.Binding_table.find_opt b.locals binding with
  | Some { cls = Some Dynamic; _ } -> true
  | Some _ -> false
  | None -> Program_facts.binding_unknown b.facts binding <> None

let program_function b binding : func option = Program_facts.Binding_table.find_opt b.funcs binding

let rec stated_dynamic (facts : Program_facts.t) ~untyped_code ~local_dynamic ~call_dynamic (e : Ast.expression) : bool =
  let stated operation position = untyped_code && Program_facts.site_unknown facts operation position <> None in
  let again = stated_dynamic facts ~untyped_code ~local_dynamic ~call_dynamic in
  match e with
  | Undefined | Null -> untyped_code
  | Name (_, Local { binding; _ }, _) -> local_dynamic binding
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when Program_facts.Binding_table.mem facts.functions binding -> call_dynamic binding
  | Binary { operator; _ } when Node_kinds.is_comparison operator -> false
  | Binary { position; _ } -> stated Binary_operation position
  | Unary { operator = Negate | Plus | Bit_not; position; _ } -> stated Unary_operation position
  | Call { position; _ } -> stated Call position
  | Member { position; _ } -> stated Member_read position
  | Index { position; _ } -> stated Index_read position
  | Logical ((And | Or), left, right) -> again left || again right
  | Logical (Nullish, _, _) -> untyped_code
  | Conditional (_, yes, no) -> again yes || again no || (untyped_code && arms_differ facts yes no)
  | _ -> false

and arms_differ facts yes no : bool =
  let is_numeric (k : Value_kind.t) : bool = match k with Integer | Number -> true | _ -> false in
  let arm (e : Ast.expression) : Value_kind.t option =
    match Node_kinds.natural facts e with Some k -> Some k | None when number_shaped facts e -> Some Value_kind.Number | None -> None
  in
  match arm yes, arm no with Some a, Some b -> (not (Value_kind.equal a b)) && not (is_numeric a && is_numeric b) | _ -> false

let is_dynamic b (e : Ast.expression) : bool =
  let call_dynamic binding = match program_function b binding with Some { result = Some Dynamic; _ } -> true | _ -> false in
  stated_dynamic b.facts ~untyped_code:b.untyped_code ~local_dynamic:(is_dynamic_local b) ~call_dynamic e

let classified b (e : Ast.expression) : class_ option =
  builtin_built e;
  if is_dynamic b e then Some Dynamic_class
  else
  match Node_kinds.natural b.facts e with
  | Some _ as k -> of_kind k
  | None when number_shaped b.facts e -> Some Number_class
  | None -> (
      match e with
      | Call { callee = Name (_, Local { binding; _ }, _); _ } when Program_facts.Binding_table.mem b.facts.functions binding -> Some Effect_class
      | _ -> None)

let write_classified b (w : Ast.write) : class_ option =
  match w with
  | Assign { target = To_name (_, Local { binding; _ }, _); _ } | Update { target = To_name (_, Local { binding; _ }, _); _ } ->
      if is_dynamic_local b binding then Some Dynamic_class
      else of_kind (Program_facts.binding_kind b.facts binding)
  | _ -> of_kind (Node_kinds.written_kind b.facts w)

let node (e : Ast.expression) form : 'form node = { form; key = e; position = Ast_places.expression_place e }

let singles what (items : Ast.element list) = Long_lists.map (function Ast.Single x -> x | Spread (_, p) -> refuse what (Some p)) items

let unbuilt_write (w : Ast.write) =
  match w with
  | Assign { target = To_name (_, Local _, _); operator = Combine _; position; _ } ->
      refuse "a compound assignment to something other than an integer or a string's `+=`" (Some position)
  | Assign { position; _ } -> refuse "an assignment other than to a local binding (=, +=, -=, *=, %= and the bitwise ones)" (Some position)
  | Update { position; _ } -> refuse "a step of anything but a local binding" (Some position)
  | Destructure (_, (Plain_value _ | Handed_value _), position) -> refuse "a destructuring assignment" (Some position)

let unbuilt (e : Ast.expression) =
  match e with
  | Call { callee; position; _ } -> refuse (Expression_text.callee_text callee) (Some position)
  | Template ([], _, _) -> refuse "a template with no text" (Ast_places.expression_place e)
  | Logical _ -> refuse "a logical of something other than booleans (its answer an operand: X3)" (Ast_places.expression_place e)
  | Conditional _ -> refuse "a conditional of no known kind" (Ast_places.expression_place e)
  | _ -> refuse (Expression_text.expression_form e) (Ast_places.expression_place e)

let rec value b (e : Ast.expression) : value =
  match classified b e with
  | Some Integer_class -> Integer (integer_node b e)
  | Some Number_class -> Number (number_node b e)
  | Some Boolean_class -> Boolean (boolean_node b e)
  | Some Text_class -> Text (text_node b e)
  | Some (Array_class items) -> Array (array_node b items e)
  | Some Effect_class -> Effect (effect_node b e)
  | Some Dynamic_class -> Dynamic (dynamic_node b e)
  | None -> unbuilt e

and slotted b ~(into : held option) (e : Ast.expression) : value =
  match into with
  | Some Dynamic -> Dynamic (dynamic b e)
  | Some (Static _) when classified b e = Some Dynamic_class -> refuse "a dynamic value in a typed place (typing refuses it first)" (Ast_places.expression_place e)
  | Some (Static Classes.Number) -> Number (number b e)
  | _ -> value b e

and passed b (callee : func) (given : Ast.element list) : value list =
  let given = singles "a call with a spread argument" given in
  if List.length callee.parameters <> List.length given then Long_lists.map (value b) given
  else Long_lists.map (fun ((p : parameter), x) -> slotted b ~into:(Some p.parameter_class) x) (Long_lists.combine callee.parameters given)

and listed_site b (e : Ast.expression) : call_site =
  match Program_facts.Node_table.find_opt b.sites e with Some s -> s | None -> failwith "kava bug: a call of a program function its body never listed"

and passing b callee (given : Ast.element list) : passing list =
  let kinds = Array.of_list (Program_facts.parameter_kinds (snd (Program_facts.Binding_table.find b.facts.functions callee))) in
  let rec each i = function
    | [] -> []
    | (argument : Ast.element) :: later ->
        let p =
          match argument with
          | Single (Ast.Number _ | Ast.Boolean _ | Ast.Text _) -> Literal_argument
          | Single (Name (_, Local { binding; _ }, _)) when Constant_bindings.top_constant b.facts.constant_bindings binding <> None -> Literal_argument
          | Single (Name (name, Local { binding; _ }, _)) ->
              let is_kind : bool =
                i < Array.length kinds
                && match Program_facts.binding_kind b.facts binding, kinds.(i) with Some k, Some kind -> Value_kind.equal k kind | _ -> false
              in
              let written_later = Inlining.written_bindings (Long_lists.map (fun (e : Ast.element) -> match e with Single x | Spread (x, _) -> Ast.Expression x) later) in
              Local_argument { local = local b name binding; aliasable = is_kind && not (Program_facts.Binding_table.mem written_later binding) }
          | _ -> Evaluated_argument
        in
        p :: each (i + 1) later
  in
  each 0 given

and integer b (e : Ast.expression) : integer =
  match classified b e with
  | Some Integer_class -> integer_node b e
  | Some Number_class -> refuse "a number (f64) operation" (Ast_places.expression_place e)
  | Some Dynamic_class -> refuse "an integer of a dynamic value (a conversion to an integer comes with the first site that needs one)" (Ast_places.expression_place e)
  | _ -> refuse "an operation on something other than integers" (Ast_places.expression_place e)

and number b (e : Ast.expression) : number =
  match classified b e with
  | Some Number_class -> number_node b e
  | Some Integer_class -> node e (Widened (integer_node b e))
  | Some Dynamic_class when narrowing_trap b e <> None -> node e (Number_narrowed (narrowing b e))
  | Some Dynamic_class -> node e (Number_of_dynamic (dynamic_node b e))
  | _ -> refuse "a number (f64) operation on something other than a number or an integer" (Ast_places.expression_place e)

and boolean b (e : Ast.expression) : boolean =
  match classified b e with
  | Some Boolean_class -> boolean_node b e
  | Some Dynamic_class when narrowing_trap b e <> None -> node e (Boolean_narrowed (narrowing b e))
  | _ -> refuse "an operation on something other than booleans" (Ast_places.expression_place e)

and text b ?what (e : Ast.expression) : text =
  match classified b e with
  | Some Text_class -> text_node b e
  | Some Dynamic_class when narrowing_trap b e <> None -> (
      let made = node e (Text_narrowed (narrowing b e)) in
      match counting b (String_counts.action b.counts e) with Some c -> node e (Counted (c, made)) | None -> made)
  | _ -> refuse (match what with Some w -> w | None -> Expression_text.expression_form e) (Ast_places.expression_place e)

and narrowing_trap b (e : Ast.expression) : trapped option = trapped_at b (Ast_places.expression_place e) (function Trap.Narrowed _ -> true | _ -> false)

and narrowing b (e : Ast.expression) : narrowed =
  match narrowing_trap b e with Some trapped -> { value = dynamic_node b e; trapped } | None -> failwith "kava bug: a narrowing with no trap stated"

and array b (e : Ast.expression) : array =
  match classified b e with
  | Some (Array_class items) -> array_node b items e
  | _ -> refuse "an item of something other than an array" (Ast_places.expression_place e)

and test b (e : Ast.expression) : boolean =
  match classified b e with
  | Some Boolean_class -> boolean_node b e
  | Some Integer_class -> node e (Integer_truth (integer_node b e))
  | Some Number_class -> node e (Number_truth (number_node b e))
  | Some Text_class -> node e (Text_truth (text_node b e))
  | Some Dynamic_class -> node e (Dynamic_truth (dynamic_node b e))
  | _ -> refuse "the truth of something other than an integer, a boolean, a string or a number" (Ast_places.expression_place e)

and part : 'given 'run. builder -> ('given -> 'run) -> 'given -> 'run part =
 fun b build e ->
  let outer = b.temporaries in
  b.temporaries <- [];
  let run = build e in
  let then_dropped = List.rev b.temporaries in
  b.temporaries <- outer;
  { run; then_dropped }

and piece b (e : Ast.expression) : piece =
  match classified b e with
  | Some Text_class -> Text_piece (text_node b e)
  | Some Integer_class -> Made (Of_integer (integer_node b e))
  | Some Boolean_class -> Made (Of_boolean (boolean_node b e))
  | Some Number_class -> Made (Of_number (number_node b e))
  | Some Dynamic_class -> Made (Of_dynamic (dynamic_node b e))
  | None -> unbuilt e
  | _ -> refuse "a piece of a string other than a string, an integer, a boolean or a number" (Ast_places.expression_place e)

and common : 'form. builder -> (Ast.expression -> 'form node) -> Ast.expression -> 'form common option =
 fun b build e ->
  match e with
  | Name (name, Local { binding; _ }, _) -> Some (Read (local b name binding))
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when Program_facts.Binding_table.mem b.facts.functions binding -> let arguments = Ast.argument_elements arguments in
      let site = listed_site b e in
      let arguments_built = passed b site.callee arguments in
      Some (Call { site; arguments = arguments_built; passing = passing b binding arguments })
  | Index { receiver; key; position; _ } ->
      Option.iter (fun what -> refuse what (Some position)) (Program_facts.index_refusal b.facts Typing_facts.Index_read e position);
      let array = array b receiver in
      Some
        (Item
           { array; index = integer b key; trapped = trapped_at b (Ast_places.expression_place e) (fun op -> op = Trap.Item_trap Trap.Indexed);
             proved = proved_in_span b (Loop_spans.Read e) })
  | Conditional (test_e, yes, no) ->
      let test = test b test_e in
      let yes = part b build yes and no = part b build no in
      let arms =
        if yes.then_dropped = [] && no.then_dropped = [] && not (String_counts.is_owned_conditional b.counts e) then Selectable (yes.run, no.run)
        else Branched (yes, no)
      in
      Some (Conditional { test; arms })
  | _ -> None

and constant_number b (e : Ast.expression) : (Value_kind.t * float) option =
  match e with
  | Name (_, Local { binding; _ }, _) -> Option.bind (Constant_bindings.top_constant b.facts.constant_bindings binding) Constant_bindings.number
  | _ -> None

and integer_node b (e : Ast.expression) : integer =
  let facts = b.facts in
  let place = Ast_places.expression_place e in
  match constant_number b e, common b (integer b) e with
  | Some (Value_kind.Integer, value), _ -> node e (Integer_constant (Int64.of_float value))
  | _, Some c -> node e (Integer_common c)
  | _, None -> (
      match e with
      | Number _ -> (
          match Node_kinds.literal facts e with
          | { kind = Value_kind.Integer; value } -> node e (Integer_constant (Int64.of_float value))
          | _ -> refuse "a number (f64)" place)
      | Unary { operator = Negate; operand; _ } ->
          node e (Negated { value = integer b operand; trapped = trapped_at b place (is_integer_trap (fun o -> o = Trap.Negated)) })
      | Unary { operator = Plus; operand; _ } -> integer b operand
      | Unary { operator = Bit_not; operand; _ } -> node e (Bit_not (integer b operand))
      | Binary { operator; left; right; _ } ->
          let l = integer b left in
          let trapped = if is_bitwise operator then None else trapped_at b ~operator place (is_integer_trap (function Trap.Overflow | Trap.Remainder -> true | _ -> false)) in
          node e (Arithmetic { operator; left = l; right = integer b right; trapped })
      | Member { receiver; key = "length"; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text -> node e (Text_length (text b receiver))
      | Member { receiver; key = "length"; _ } when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
          node e (Array_length (array b receiver))
      | Call { callee = Name ((("div_trunc" | "div_floor") as name), (Global _ | Undeclared), at); arguments = [ (Single l | Handed_argument l | Inout_argument l | Lent_argument { place = l; _ }); (Single r | Handed_argument r | Inout_argument r | Lent_argument { place = r; _ }) ]; _ } ->
          let left = integer b l in
          let floored = name = "div_floor" in
          let trapped =
            match trapped_at b (Some at) (is_integer_trap (fun o -> o = if floored then Trap.Floored else Trap.Divided)) with
            | Some t -> t
            | None -> failwith "kava bug: a division with no trap stated"
          in
          node e (Divided { floored; left; right = integer b r; at; trapped })
      | Call { callee = Name ("to_i32_wrapped", (Global _ | Undeclared), at); arguments = [ (Single a | Handed_argument a | Inout_argument a | Lent_argument { place = a; _ }) ]; _ } -> (
          match classified b a with
          | Some Integer_class -> node e (Wrapped { value = integer_node b a; at; trapped = trapped_at b (Some at) (is_integer_trap (fun o -> o = Trap.Wrapped)) })
          | _ -> node e (Number_wrapped { value = number b a; at; trapped = trapped_at b (Some at) (is_integer_trap (fun o -> o = Trap.Wrapped)) }))
      | Call { callee = Name ((("to_i32" | "to_i64") as name), (Global _ | Undeclared), at); arguments = [ (Single a | Handed_argument a | Inout_argument a | Lent_argument { place = a; _ }) ]; _ } ->
          let width : Kava_integers.integer_type = if name = "to_i32" then I32 else I64 in
          let source =
            match classified b a with
            | Some Integer_class -> Integer_source (integer_node b a)
            | Some Number_class -> Number_source (number_node b a)
            | _ -> refuse ("a " ^ name ^ " of something other than a number or an integer") (Some at)
          in
          let trapped =
            match trapped_at b (Some at) (is_integer_trap (fun o -> o = Trap.Converted)) with Some t -> Some t | None -> trapped_at b (Some at) is_kept_trap
          in
          node e (Converted { width; source; at; trapped })
      | Call { callee = Name (math_name, (Global _ | Undeclared), _); arguments; _ } when Builtin_table.is_math_function math_name -> let arguments = Ast.argument_elements arguments in
          let math = Option.get (Builtin_table.math_function math_name) in
          let trapped = if math = Abs then trapped_at b place (is_integer_trap (fun o -> o = Trap.Absolute)) else None in
          node e (Integer_math { math; arguments = Long_lists.map (integer b) (singles "a spread argument of Math's" arguments); trapped })
      | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ (Single x | Handed_argument x | Inout_argument x | Lent_argument { place = x; _ }) ]; _ }
        when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
          let array = array b receiver in
          node e (Pushed { array; value = slotted b ~into:(Some (Static array.form.items)) x })
      | _ -> unbuilt e)

and number_node b (e : Ast.expression) : number =
  let facts = b.facts in
  let place = Ast_places.expression_place e in
  match constant_number b e, common b (number b) e with
  | Some (Value_kind.Number, value), _ -> node e (Number_constant value)
  | Some (Value_kind.Integer, value), _ -> node e (Widened (node e (Integer_constant (Int64.of_float value))))
  | _, Some c -> node e (Number_common c)
  | _, None -> (
      match e with
      | Number _ -> (
          match Node_kinds.literal facts e with
          | { kind = Value_kind.Number; value } -> node e (Number_constant value)
          | { kind = Value_kind.Integer; value } -> node e (Widened (node e (Integer_constant (Int64.of_float value))))
          | _ -> refuse "a number (f64)" place)
      | Name ("Infinity", (Global _ | Undeclared), _) -> node e (Number_constant Float.infinity)
      | Name ("NaN", (Global _ | Undeclared), _) -> node e (Number_constant Float.nan)
      | Unary { operator = Negate; operand; _ } -> node e (Number_negated (number b operand))
      | Unary { operator = Plus; operand; _ } -> number b operand
      | Binary { operator = (Add | Subtract | Multiply | Divide | Remainder) as operator; left; right; _ } ->
          let l = number b left in
          node e (Number_arithmetic (operator, l, number b right))
      | Binary _ -> refuse "a number (f64) operation" place
      | Call { callee = Name ("to_number", (Global _ | Undeclared), at); arguments = [ (Single a | Handed_argument a | Inout_argument a | Lent_argument { place = a; _ }) ]; _ } -> node e (To_number { value = number b a; at; trapped = trapped_at b (Some at) is_kept_trap })
      | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ (Single s | Handed_argument s | Inout_argument s | Lent_argument { place = s; _ }) ]; _ } when Node_kinds.natural facts s = Some Value_kind.Text -> node e (Text_read (text_node b s))
      | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ (Single s | Handed_argument s | Inout_argument s | Lent_argument { place = s; _ }) ]; _ } when classified b s = Some Dynamic_class -> node e (Number_of_dynamic (dynamic_node b s))
      | Call { callee = Name (math_name, (Global _ | Undeclared), _); arguments; _ } when Builtin_table.is_math_function math_name -> let arguments = Ast.argument_elements arguments in
          let math = Option.get (Builtin_table.math_function math_name) in
          node e (Number_math { math; arguments = Long_lists.map (number b) (singles "a spread argument of Math's" arguments) })
      | _ -> unbuilt e)

and boolean_node b (e : Ast.expression) : boolean =
  let place = Ast_places.expression_place e in
  match common b (boolean b) e with
  | Some c -> node e (Boolean_common c)
  | None -> (
      match e with
      | Boolean v -> node e (Boolean_constant v)
      | Unary { operator = Not; operand; _ } -> node e (Not (test b operand))
      | Binary { operator; left; right; _ }
        when Node_kinds.is_comparison operator && (classified b left = Some Dynamic_class || classified b right = Some Dynamic_class) ->
          let l = dynamic b left in
          node e (Compared (Dynamics_compared (operator, l, dynamic b right)))
      | Binary { operator; left; right; position; _ } when Node_kinds.is_comparison operator -> (
          match Node_kinds.compared b.facts ~operator left right with
          | Compared Value_kind.Integer ->
              let l = integer b left in
              node e (Compared (Integers_compared (operator, l, integer b right)))
          | Compared Value_kind.Boolean when operator = Strict_equal || operator = Strict_not_equal ->
              let l = boolean b left in
              node e (Compared (Booleans_equal { equal = operator = Strict_equal; left = l; right = boolean b right }))
          | Never_equal ->
              let l = value b left in
              node e (Compared (Never_equal { unequal = operator = Strict_not_equal; left = l; right = value b right }))
          | Compared Value_kind.Text ->
              let what = "a comparison of a string with something other than a string" in
              let l = text b ~what left in
              node e (Compared (Texts_compared (operator, l, text b ~what right)))
          | Compared Value_kind.Number ->
              let l = number b left in
              node e (Compared (Numbers_compared (operator, l, number b right)))
          | Compared _ -> refuse "a comparison of arrays or records (their identity)" (Some position))
      | Logical (((And | Or) as operator), left, right) ->
          let l = test b left in
          node e (Logical { operator; left = l; right = part b (test b) right })
      | Logical _ -> refuse (Expression_text.expression_form e) place
      | _ -> unbuilt e)

and text_node b (e : Ast.expression) : text =
  let facts = b.facts in
  let made =
    (
        match common b (fun e -> text b e) e with
        | Some c -> node e (Text_common c)
        | None -> (
            match e with
            | Text s -> node e (Constant_text s)
            | Unary { operator = Type_of; operand; _ } -> node e (Type_text (dynamic b operand))
            | Template (first :: _, [], _) -> node e (Constant_text first)
            | Template (first :: rest, expressions, _) ->
                node e (Template (first, Long_lists.map (fun (x, after) -> (piece b x, after)) (Long_lists.combine expressions rest)))
            | Binary { operator = Add; left; right; _ } ->
                let l = piece b left in
                node e (Joined_text (l, piece b right))
            | Call { callee = Member { receiver; key = "slice"; position = at; _ }; arguments = [ (Single a | Handed_argument a | Inout_argument a | Lent_argument { place = a; _ }); (Single z | Handed_argument z | Inout_argument z | Lent_argument { place = z; _ }) ]; _ }
              when Node_kinds.natural facts receiver = Some Value_kind.Text ->
                let t = text b receiver in
                let from = slice_end b ~at a in
                node e (Text_slice { text = t; from; upto = slice_end b ~at z })
            | Call { callee = Member { receiver; key = "join"; position = at; _ }; arguments = [ (Single separator | Handed_argument separator | Inout_argument separator | Lent_argument { place = separator; _ }) ]; _ }
              when Node_kinds.natural facts receiver = Some (Value_kind.Array Kava_types.Text) -> (
                let a = array b receiver in
                match classified b separator with
                | Some Text_class -> node e (Joined_items { array = a; separator = text_node b separator })
                | _ -> refuse "a join's separator other than a string" (Some at))
            | _ -> unbuilt e))
  in
  match counting b (String_counts.action b.counts e) with Some c -> node e (Counted (c, made)) | None -> made

and slice_end b ~at (e : Ast.expression) : slice_end =
  let rec literal (x : Ast.expression) =
    match x with
    | Number (f, _, _) when Float.is_integer f && Float.abs f < 9007199254740992.0 -> Some (Int64.of_float f)
    | Unary { operator = Negate; operand; _ } -> Option.map Int64.neg (literal operand)
    | _ -> None
  in
  match literal e, classified b e with
  | Some n, _ -> Literal_end n
  | None, Some Integer_class -> Integer_end (integer_node b e)
  | None, _ -> refuse "a string's slice of a number's end" (Some at)

and array_node b items (e : Ast.expression) : array =
  let array_made made = node e { items; made } in
  match e with
  | Conditional _ -> refuse "a conditional of something other than integers, booleans, strings or numbers" (Ast_places.expression_place e)
  | _ -> (
      match common b (array b) e with
      | Some c -> array_made (Array_common c)
      | None -> (
          match e with
          | Array_lit (elements, _) -> array_made (Array_literal (Long_lists.map (slotted b ~into:(Some (Static items))) (singles "an array literal with a spread" elements)))
          | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> array_made Program_arguments
          | _ -> unbuilt e))

and effect_node b (e : Ast.expression) : effect =
  match e with
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when Program_facts.Binding_table.mem b.facts.functions binding -> let arguments = Ast.argument_elements arguments in
      let site = listed_site b e in
      let arguments_built = passed b site.callee arguments in
      node e (Effect_call { site; arguments = arguments_built; passing = passing b binding arguments })
  | _ -> unbuilt e

and dynamic b (e : Ast.expression) : dynamic =
  match (e, classified b e) with
  | (Undefined | Null), _ | _, Some Dynamic_class -> dynamic_node b e
  | _, Some _ -> (
      match value b e with
      | Text ({ form = Counted _; _ } as t) -> node e (Boxed (Text t))
      | Text t when String_counts.is_owned_text b.counts e -> node e (Boxed (Text (node e (Counted ({ shares = false; kept = Given_to_its_place }, t)))))
      | v -> node e (Boxed v))
  | _, None -> unbuilt e

and dynamic_node b (e : Ast.expression) : dynamic =
  let is_dynamic_receiver receiver : bool = classified b receiver = Some Dynamic_class in
  match e with
  | Index { receiver; position; _ } when is_dynamic_receiver receiver -> refuse "an item of a dynamic value (column 3, arrays)" (Some position)
  | _ ->
  match common b (dynamic b) e with
  | Some c -> node e (Dynamic_common c)
  | None -> (
      match e with
      | Undefined -> node e Undefined_value
      | Null -> node e Null_value
      | Unary { operator = (Negate | Plus | Bit_not) as operator; operand; _ } -> node e (Dynamic_unary (operator, dynamic b operand))
      | Binary { operator; left; right; _ } ->
          let l = dynamic b left in
          node e (Dynamic_binary (operator, l, dynamic b right))
      | Logical (operator, left, right) ->
          let l = dynamic b left in
          node e (Dynamic_logical { operator; left = l; right = part b (dynamic b) right })
      | Call { callee = Name (math_name, (Global _ | Undeclared), _); arguments; _ } when Builtin_table.is_math_function math_name -> let arguments = Ast.argument_elements arguments in
          let math = Option.get (Builtin_table.math_function math_name) in
          let arguments = Long_lists.map (number b) (singles "a spread argument of Math's" arguments) in
          node e (Boxed (Number (node e (Number_math { math; arguments }))))
      | Call { callee = Member { receiver; key; position; _ }; _ } when is_dynamic_receiver receiver -> refuse ("a method of a dynamic value, `." ^ key ^ "` (column 2, strings, and the columns after it)") (Some position)
      | Member { receiver; key; position; _ } when is_dynamic_receiver receiver -> refuse ("a member of a dynamic value, `." ^ key ^ "` (column 4, records; a string's own, column 2)") (Some position)
      | _ -> unbuilt e)

let opened b = b.blocks <- ref [] :: b.blocks

let closed b statements : block =
  match b.blocks with
  | holds :: outer ->
      b.blocks <- outer;
      { statements; holds = !holds }
  | [] -> refuse "a block closed that was never opened" None

let releases b ~depth =
  let open_blocks = List.length b.blocks in
  Long_lists.concat_map (fun holds -> !holds) (List.filteri (fun i _ -> open_blocks - i > depth) b.blocks)

let exit_index b ~is_target =
  let rec find i = function
    | [] -> None
    | br :: rest -> if is_target br then Some (i, br) else find (i + 1) rest
  in
  find 0 b.breakables

let loop_body b ~labels ~is_loop make =
  b.breakables <- { labels; is_loop; depth = List.length b.blocks } :: b.breakables;
  let result = make () in
  b.breakables <- List.tl b.breakables;
  result

let refused_form (s : Ast.statement) =
  let what, place = Ast_places.statement_form s in
  refuse what place

let undefined_returned () : value part = { run = Dynamic (node Ast.Undefined Undefined_value); then_dropped = [] }

let rec statements b (ss : Ast.statement list) : statement list = List.concat_map (statement b) ss

and nested_block b (s : Ast.statement) : block =
  opened b;
  let inner = match s with Block_statement { statements = ss; _ } -> statements b ss | s -> statement b s in
  closed b inner

and text_write b (w : Ast.write) name binding : statement =
  let place = local b name binding in
  let text_part = part b (text b ~what:"a string write of something other than a string") in
  let counted : bool = String_counts.is_counted_name b.counts binding in
  let position = Ast_places.write_place w in
  match w, String_counts.append_plan b.counts w with
  | Assign { operator = Combine Add; value = (Plain_value value | Handed_value value); _ }, Some { in_place = true; _ }
  | Assign { operator = Set; value = Plain_value (Binary { operator = Add; right = value; _ }); _ }, Some { in_place = true; _ } ->
      let r = text_piece_part b value in
      Text_append { place; right = fst r; then_dropped = snd r; append = In_place; position }
  | Assign { operator = Combine Add; value = (Plain_value value | Handed_value value); _ }, plan ->
      let old_held : bool = String_counts.is_target_read_held b.counts w || (match plan with Some p -> p.old_held | None -> false) in
      let r = text_piece_part b value in
      Text_append { place; right = fst r; then_dropped = snd r; append = Joined { old_held; old = (if counted then Old_dropped else Old_kept) }; position }
  | Assign { operator = Set; value = (Plain_value value | Handed_value value); _ }, _ -> Text_write { place; value = text_part value; old = (if counted then Old_dropped else Old_kept); position }
  | _ -> refuse "a compound assignment to something other than an integer or a string's `+=`" (Some position)

and written b (w : Ast.write) : statement = Write { write = part b (built_write b) w; position = Ast_places.write_place w }

and built_write b (w : Ast.write) : write =
  let place = Some (Ast_places.write_place w) in
  let cls = write_classified b w in
  match w, cls with
  | Assign { target = To_name (name, Local { binding; _ }, _); operator = Set; value = (Plain_value value | Handed_value value); _ }, _ -> Assigned { place = local b name binding; value = value_at b w cls value }
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = (Plain_value value | Handed_value value); _ }, _ ->
      let array = array b receiver in
      let index = integer b key in
      Stored
        { array; index; value = value_at b w cls value; old = (if is_text_array b receiver then Old_dropped else Old_kept);
          trapped = trapped_at b place (fun op -> op = Trap.Item_trap Trap.Stored); proved = proved_in_span b (Loop_spans.Store w) }
  | Assign { target = To_name (name, Local { binding; _ }, _); operator = Combine operator; value = (Plain_value value | Handed_value value); _ }, Some Integer_class ->
      let trapped = trapped_at b ~operator place (is_integer_trap (function Trap.Compound _ -> true | _ -> false)) in
      Integer_compound { place = local b name binding; operator; value = integer b value; trapped }
  | Assign { target = To_name (name, Local { binding; _ }, _); operator = Combine ((Add | Subtract | Multiply | Divide | Remainder) as operator); value = (Plain_value value | Handed_value value); _ }, Some Number_class ->
      Number_compound { place = local b name binding; operator; value = number b value }
  | Assign { target = To_name (name, Local { binding; _ }, _); operator = Combine operator; value = (Plain_value value | Handed_value value); _ }, Some Dynamic_class ->
      Dynamic_compound { place = local b name binding; operator; value = dynamic b value }
  | Update { target = To_name (name, Local { binding; _ }, _); step; _ }, Some Integer_class ->
      let operator : Operators.binary_operator = match step with Increment -> Add | Decrement -> Subtract in
      let trapped = trapped_at b ~operator place (is_integer_trap (function Trap.Stepped _ -> true | _ -> false)) in
      Integer_step { place = local b name binding; step; trapped }
  | Update { target = To_name (name, Local { binding; _ }, _); step; _ }, Some Number_class -> Number_step { place = local b name binding; step }
  | Update { target = To_name (name, Local { binding; _ }, _); step; _ }, Some Dynamic_class -> Dynamic_step { place = local b name binding; step }
  | _ -> unbuilt_write w

and value_at b (w : Ast.write) (cls : class_ option) (v : Ast.expression) : value =
  match cls with
  | Some Integer_class -> Integer (integer b v)
  | Some Number_class -> Number (number b v)
  | Some Boolean_class -> Boolean (boolean b v)
  | Some Text_class -> Text (text b v)
  | Some (Array_class _) -> Array (array b v)
  | Some Dynamic_class -> Dynamic (dynamic b v)
  | Some Effect_class | None -> unbuilt_write w

and text_piece_part b (e : Ast.expression) =
  let outer = b.temporaries in
  b.temporaries <- [];
  let p = piece b e in
  let then_dropped = List.rev b.temporaries in
  b.temporaries <- outer;
  (p, then_dropped)

and spanned : 'a. builder -> Ast.statement -> (span option -> 'a) -> 'a =
 fun b s build ->
  let span, accesses = loop_span b s in
  let outer = b.span_accesses in
  b.span_accesses <- Long_lists.append accesses outer;
  let built = build span in
  b.span_accesses <- outer;
  built

and statement b (s : Ast.statement) : statement list =
  match s with
  | Expression (Call { callee; arguments = [ (Single printed | Handed_argument printed | Inout_argument printed | Lent_argument { place = printed; _ }) ]; _ }) when is_print_line callee && classified b printed = Some Dynamic_class ->
      [ Print_dynamic (part b (dynamic b) printed) ]
  | Expression (Call { callee; arguments = [ (Single printed | Handed_argument printed | Inout_argument printed | Lent_argument { place = printed; _ }) ]; _ }) when is_print_line callee -> [ Print (part b (text b ~what:"print_line of a value other than a string") printed) ]
  | Expression (Call { callee; position; _ }) when is_print_line callee -> refuse "print_line of other than one string" (Some position)
  | Effect (Assign { target = To_name (name, Local { binding; _ }, _); _ } as w) when is_text_binding b binding -> [ text_write b w name binding ]
  | Effect w -> [ written b w ]
  | Expression e -> [ Run (part b (value b) e) ]
  | Declare_owned owned -> statement b (Ast.declared_view owned)
  | Declare ((Let | Const), declarators) ->
      Long_lists.concat_map
        (fun (d : Ast.declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some _ when Constant_bindings.top_constant b.facts.constant_bindings binding <> None -> []
          | Leaf (To_name (name, Local { binding; _ }, _)), Some (Plain_value init | Handed_value init) ->
              let declared = local b name binding in
              let value = part b (slotted b ~into:declared.cls) init in
              let held =
                if (is_text_binding b binding && String_counts.is_holding b.counts binding) || (declared.cls = Some Dynamic && not (Program_facts.Binding_table.mem b.facts.top_level binding && List.mem binding (Global_uses.named b.facts.global_uses))) then begin
                  let h = Hold (fresh b) in
                  held_in_block b h;
                  Some h
                end
                else None
              in
              [ Declare { local = declared; value; held; position = d.position } ]
          | _ -> refuse "a declaration other than one name with its value" (Some d.position))
        declarators
  | Declare (Self_name, _) -> refused_form s
  | If (condition, yes, no) ->
      let test = part b (test b) condition in
      let yes = nested_block b yes in
      [ If { test; yes; no = nested_block b no } ]
  | While { test = condition; body; order = Test_first _; labels } ->
      spanned b s (fun span ->
          let test_first = part b (test b) condition in
          let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
          [ Loop { test_first = Some test_first; body; update = []; test_after = None; labels; span } ])
  | While { test = condition; body; order = Test_after; labels } ->
      spanned b s (fun span ->
          let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
          [ Loop { test_first = None; body; update = []; test_after = Some (part b (test b) condition); labels; span } ])
  | For { init; test = condition; update; body; labels; _ } ->
      opened b;
      let init = statement b init in
      let loop =
        spanned b s (fun span ->
            let test_first = Option.map (part b (test b)) condition in
            let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
            let update = match update with Some (Stepped_by w) -> statement b (Effect w) | Some (Evaluated u) -> statement b (Expression u) | None -> [] in
            [ Loop { test_first; body; update; test_after = None; labels; span } ])
      in
      [ Scope (closed b (Long_lists.append init loop)) ]
  | For_of { labels; pattern = Leaf (To_name (name, Local { binding; _ }, _)); iterable; body; _ }
    when (match Node_kinds.natural b.facts iterable with Some (Value_kind.Array _) -> true | _ -> false) ->
      let array = part b (array b) iterable in
      let item_held = ref None in
      let body =
        loop_body b ~labels ~is_loop:true (fun () ->
            opened b;
            if is_text_binding b binding && String_counts.is_holding b.counts binding then begin
              let h = Hold (fresh b) in
              held_in_block b h;
              item_held := Some h
            end;
            let inner = match body with Block_statement { statements = ss; _ } -> statements b ss | s -> statement b s in
            closed b inner)
      in
      [ Items { array; item = local b name binding; item_held = !item_held; body; labels } ]
  | For_of { pattern = Leaf _; iterable; _ } -> refuse "an item of something other than an array" (Ast_places.expression_place iterable)
  | For_of _ -> refused_form s
  | Block_statement { statements = ss; _ } ->
      opened b;
      let inner = statements b ss in
      [ Scope (closed b inner) ]
  | Break label -> (
      let is_target br : bool = match label with None -> true | Some l -> br.is_loop && List.mem l br.labels in
      match exit_index b ~is_target with
      | Some (i, br) -> [ Leave { exit = Break_to i; releases = releases b ~depth:br.depth } ]
      | None -> refuse "a labelled `break` out of a statement other than a loop" None)
  | Continue None -> (
      match exit_index b ~is_target:(fun br -> br.is_loop) with
      | Some (i, br) -> [ Leave { exit = Continue_to i; releases = releases b ~depth:br.depth } ]
      | None -> refuse "a continue outside a loop" None)
  | Continue (Some _) -> refuse "a labelled `continue` (no program needs one)" None
  | Labelled (_, inner) -> statement b inner
  | Switch { discriminant; cases; _ } ->
      opened b;
      let kind, place = (Node_kinds.arm_kind b.facts discriminant, Ast_places.expression_place discriminant) in
      let switched_cases : 'form. Value_kind.t -> (Ast.expression -> 'form node) -> 'form case list =
       fun kind build ->
        loop_body b ~labels:[] ~is_loop:false (fun () ->
            Long_lists.map
              (fun (c : Ast.case) ->
                let test =
                  Option.map
                    (fun t ->
                      match Node_kinds.compared_kinds (Some kind) (Node_kinds.arm_kind b.facts t) with
                      | Compared k when Value_kind.equal k kind -> Equal_to (part b build t)
                      | Never_equal -> Never_equal_to (part b (value b) t)
                      | Compared _ -> refuse "a case of another kind than its discriminant" (Ast_places.expression_place t))
                    c.test
                in
                opened b;
                let inner = statements b c.statements in
                { test; body = closed b inner })
              cases)
      in
      let switched, discriminant_held =
        match kind with
        | Some Value_kind.Integer ->
            let d = part b (integer b) discriminant in
            (Integer_switch (d, switched_cases Value_kind.Integer (integer b)), None)
        | Some Value_kind.Text ->
            let d = part b (fun e -> text b e) discriminant in
            let held = match d.run.form with Counted ({ kept = Until_scope_end h; _ }, _) -> Some h | _ -> None in
            (Text_switch (d, switched_cases Value_kind.Text (fun e -> text b e)), held)
        | _ -> refuse "a `switch` on something other than an integer or a string" place
      in
      [ Scope (closed b [ Switch { switched; discriminant_held } ]) ]
  | Return Undefined when b.returns = Some Dynamic -> [ Return { value = Some (undefined_returned ()); releases = releases b ~depth:0 } ]
  | Return Undefined -> [ Return { value = None; releases = releases b ~depth:0 } ]
  | Return e ->
      let value = part b (slotted b ~into:b.returns) e in
      [ Return { value = Some value; releases = releases b ~depth:0 } ]
  | Empty -> []
  | Function_declaration { slot = Local { binding; _ }; _ } when Program_facts.Binding_table.mem b.facts.functions binding -> []
  | Function_declaration _ -> refused_form s

let call_sites b (statements : Ast.statement list) : call_site list =
  Long_lists.map
    (fun (s : Inlining.site) ->
      match s.call with
      | Call { callee = Name (_, Local { binding; _ }, _); _ } ->
          let c = { site = Program_facts.Node_table.length b.sites; callee = Program_facts.Binding_table.find b.funcs binding; loops = s.depth; site_at = s.position } in
          Program_facts.Node_table.replace b.sites s.call c;
          c
      | _ -> failwith "kava bug: a call site with no named callee")
    (Inlining.body_sites b.facts b.graph statements)

let function_body b (binding, (f : Program_facts.top_function)) : function_body =
  let definition = f.definition in
  let signature = Program_facts.Binding_table.find b.funcs binding in
  let parameters =
    Long_lists.mapi
      (fun i ((p : parameter_name), (given : parameter)) ->
        let binding = Binding.nth definition.base i in
        match given.parameter_class with
        | Dynamic ->
            let l = { local = Program_facts.Binding_table.length b.locals; name = p.name; cls = Some Dynamic } in
            Program_facts.Binding_table.replace b.locals binding l;
            l
        | Static _ -> local b p.name binding)
      (Long_lists.combine (Ast.parameter_bindings definition.parameters) signature.parameters)
  in
  let calls = call_sites b definition.statements in
  b.returns <- signature.result;
  b.untyped_code <- (match f.signature with Some { typed_code; _ } -> not typed_code | None -> false);
  opened b;
  let held_parameters =
    List.filter_map
      (fun ((p : local), binding) ->
        if (is_text_binding b binding && String_counts.is_holding b.counts binding) || p.cls = Some Dynamic then begin
          let h = Hold (fresh b) in
          held_in_block b h;
          Some (p, h)
        end
        else None)
      (Long_lists.mapi (fun i p -> (p, Binding.nth definition.base i)) parameters)
  in
  let inner = statements b definition.statements in
  let inner = if signature.result = Some Dynamic then Long_lists.append inner [ Return { value = Some (undefined_returned ()); releases = releases b ~depth:0 } ] else inner in
  b.untyped_code <- false;
  { signature; parameters; held_parameters; body = closed b inner; calls }

let top_functions (facts : Program_facts.t) : (Binding.t * Program_facts.top_function) list =
  Long_lists.map (fun (binding, (_, f)) -> (binding, f))
    (List.sort (fun (_, (a, _)) (_, (c, _)) -> compare a c) (Program_facts.Binding_table.fold (fun binding entry acc -> (binding, entry) :: acc) facts.functions []))

let counted_nodes (p : program) : (counted * key * key) list =
  let found = ref [] in
  let rec value (v : value) =
    match v with
    | Integer x -> integer x
    | Number x -> number x
    | Boolean x -> boolean x
    | Text x -> text x
    | Array x -> array x
    | Effect { form = Effect_call { arguments; _ }; _ } -> List.iter value arguments
    | Dynamic x -> dynamic x
  and dynamic (e : dynamic) =
    match e.form with
    | Boxed v -> value v
    | Dynamic_common c -> common dynamic c
    | Undefined_value | Null_value -> ()
    | Dynamic_unary (_, x) -> dynamic x
    | Dynamic_binary (_, l, r) ->
        dynamic l;
        dynamic r
    | Dynamic_logical { left; right; _ } ->
        dynamic left;
        dynamic right.run
  and common : 'form. ('form node -> unit) -> 'form common -> unit =
   fun visit c ->
    match c with
    | Read _ -> ()
    | Call { arguments; _ } -> List.iter value arguments
    | Item { array = a; index } ->
        array a;
        integer index
    | Conditional { test; arms = Selectable (y, n) } ->
        boolean test;
        visit y;
        visit n
    | Conditional { test; arms = Branched (y, n) } ->
        boolean test;
        visit y.run;
        visit n.run
  and integer (e : integer) =
    match e.form with
    | Integer_constant _ -> ()
    | Integer_common c -> common integer c
    | Negated { value = x; _ } | Bit_not x | Wrapped { value = x; _ } -> integer x
    | Arithmetic { left = l; right = r; _ } | Divided { left = l; right = r; _ } ->
        integer l;
        integer r
    | Text_length t -> text t
    | Array_length a -> array a
    | Pushed { array = a; value = v } ->
        array a;
        value v
    | Converted { source = Integer_source x; _ } -> integer x
    | Converted { source = Number_source x; _ } | Number_wrapped { value = x; _ } -> number x
    | Integer_math { arguments; _ } -> List.iter integer arguments
  and number (e : number) =
    match e.form with
    | Number_constant _ -> ()
    | Number_common c -> common number c
    | Widened x -> integer x
    | Number_negated x | To_number { value = x; _ } -> number x
    | Number_arithmetic (_, l, r) ->
        number l;
        number r
    | Number_math { arguments; _ } -> List.iter number arguments
    | Text_read t -> text t
    | Number_of_dynamic x | Number_narrowed { value = x; _ } -> dynamic x
  and boolean (e : boolean) =
    match e.form with
    | Boolean_constant _ -> ()
    | Boolean_common c -> common boolean c
    | Not x -> boolean x
    | Integer_truth x -> integer x
    | Number_truth x -> number x
    | Text_truth x -> text x
    | Dynamic_truth x | Boolean_narrowed { value = x; _ } -> dynamic x
    | Compared (Dynamics_compared (_, l, r)) ->
        dynamic l;
        dynamic r
    | Compared (Integers_compared (_, l, r)) ->
        integer l;
        integer r
    | Compared (Booleans_equal { left; right; _ }) ->
        boolean left;
        boolean right
    | Compared (Texts_compared (_, l, r)) ->
        text l;
        text r
    | Compared (Numbers_compared (_, l, r)) ->
        number l;
        number r
    | Compared (Never_equal { left; right; _ }) ->
        value left;
        value right
    | Logical { left; right; _ } ->
        boolean left;
        boolean right.run
  and text (e : text) =
    match e.form with
    | Constant_text _ -> ()
    | Text_common c -> common text c
    | Counted (c, inner) ->
        found := (c, e.key, inner.key) :: !found;
        text inner
    | Joined_text (l, r) ->
        piece l;
        piece r
    | Template (_, pieces) -> List.iter (fun (p, _) -> piece p) pieces
    | Text_slice { text = t; from; upto } ->
        text t;
        slice_end from;
        slice_end upto
    | Joined_items { array = a; separator } ->
        array a;
        text separator
    | Type_text d | Text_narrowed { value = d; _ } -> dynamic d
  and slice_end (s : slice_end) = match s with Literal_end _ -> () | Integer_end x -> integer x
  and piece (p : piece) = match p with Text_piece x -> text x | Made m -> made m
  and made (m : made) = match m with Of_integer x -> integer x | Of_boolean x -> boolean x | Of_number x -> number x | Of_dynamic x -> dynamic x
  and array (e : array) =
    match e.form.made with
    | Array_common c -> common array c
    | Array_literal items -> List.iter value items
    | Program_arguments -> ()
  and case_test : 'form. ('form node -> unit) -> 'form case_test -> unit =
   fun visit t -> match t with Equal_to p -> visit p.run | Never_equal_to p -> value p.run
  and statement (s : statement) =
    match s with
    | Run p | Declare { value = p; _ } -> value p.run
    | Print p | Text_write { value = p; _ } -> text p.run
    | Print_dynamic p -> dynamic p.run
    | Write { write = p; _ } -> write p.run
    | Text_append { right; _ } -> piece right
    | If { test; yes; no; _ } ->
        boolean test.run;
        block yes;
        block no
    | Loop { test_first; body; update; test_after; _ } ->
        Option.iter (fun (p : boolean part) -> boolean p.run) test_first;
        block body;
        List.iter statement update;
        Option.iter (fun (p : boolean part) -> boolean p.run) test_after
    | Items { array = a; body; _ } ->
        array a.run;
        block body
    | Switch { switched = Integer_switch (d, cases); _ } ->
        integer d.run;
        List.iter
          (fun (c : integer_form case) ->
            Option.iter (case_test integer) c.test;
            block c.body)
          cases
    | Switch { switched = Text_switch (d, cases); _ } ->
        text d.run;
        List.iter
          (fun (c : text_form case) ->
            Option.iter (case_test text) c.test;
            block c.body)
          cases
    | Scope b -> block b
    | Leave _ -> ()
    | Return { value = v; _ } -> Option.iter (fun (p : value part) -> value p.run) v
  and write (w : write) =
    match w with
    | Assigned { value = v; _ } -> value v
    | Stored { array = a; index; value = v; _ } ->
        array a;
        integer index;
        value v
    | Integer_compound { value = x; _ } -> integer x
    | Number_compound { value = x; _ } -> number x
    | Dynamic_compound { value = x; _ } -> dynamic x
    | Integer_step _ | Number_step _ | Dynamic_step _ -> ()
  and block (b : block) = List.iter statement b.statements in
  List.iter (fun (f : function_body) -> block f.body) p.functions;
  block p.entry;
  List.rev !found

(* debt q279: lookups by key (node_key, Key_table), each deleted when its fact moves onto the node *)
let node_key (e : Ast.expression) : key = e

module Key_table = Program_facts.Node_table


let rec source_writes (e : Ast.expression) : bool =
  match e with
  | Call _ -> true
  | Unary { operand; _ } -> source_writes operand
  | Binary { left; right; _ } -> source_writes left || source_writes right
  | Logical (_, a, c) -> source_writes a || source_writes c
  | Conditional (a, c, d) -> source_writes a || source_writes c || source_writes d
  | _ -> false

let writes (e : 'form node) : bool = source_writes e.key

let value_writes (v : value) : bool =
  match v with
  | Integer e -> writes e
  | Number e -> writes e
  | Boolean e -> writes e
  | Text e -> writes e
  | Array e -> writes e
  | Effect e -> writes e
  | Dynamic e -> writes e

let piece_writes (p : piece) : bool =
  match p with Text_piece e -> writes e | Made (Of_integer e) -> writes e | Made (Of_boolean e) -> writes e | Made (Of_number e) -> writes e | Made (Of_dynamic e) -> writes e

let rec returns_one (gives : Ast.expression -> bool) (statements : Ast.statement list) : bool = List.exists (statement_returns_one gives) statements

and statement_returns_one gives (s : Ast.statement) : bool =
  match s with
  | Return Undefined -> false
  | Return e -> gives e
  | If (_, yes, no) -> statement_returns_one gives yes || statement_returns_one gives no
  | While { body; _ } | For { body; _ } | For_of { body; _ } | Labelled (_, body) -> statement_returns_one gives body
  | Block_statement { statements; _ } -> returns_one gives statements
  | Switch { cases; _ } -> List.exists (fun (c : Ast.case) -> returns_one gives c.statements) cases
  | _ -> false

let func_record (graph : Call_graph.t) i (binding, (f : Program_facts.top_function)) : func =
  let definition = f.definition in
  let position = Some definition.position in
  (match Ast.parameter_binding definition.parameters with
   | Plain -> ()
   | Patterned { rest = Some _; _ } -> refuse "a function's rest parameter" position
   | Patterned { rest = None; _ } -> refuse "a function's parameter pattern or default" position);
  let signature = match f.signature with Some s -> s | None -> refuse "a function with no signature (no type written on its parameters or result)" position in
  if List.length signature.parameters <> List.length (Ast.parameter_bindings definition.parameters) then refuse "a function whose signature has no entry for each parameter" position;
  let written = Inlining.written_bindings definition.statements in
  let parameters =
    Long_lists.mapi
      (fun i ((p : Typing_facts.parameter), (name : parameter_name)) ->
        let written = Program_facts.Binding_table.mem written (Binding.nth definition.base i) in
        match p.shape with
        | None -> { parameter_class = Dynamic; parameter_at = name.position; written }
        | Some shape -> (
            match Classes.of_shape shape with
            | Some c -> { parameter_class = Static c; parameter_at = name.position; written }
            | None -> refuse "a parameter of no class (a bigint or a class instance)" (Some name.position)))
      (Long_lists.combine signature.parameters (Ast.parameter_bindings definition.parameters))
  in
  let result : held option =
    match signature.result with
    | Void -> None
    | Untyped -> if returns_one (fun _ -> true) definition.statements then Some Dynamic else None
    | Value shape -> ( match Classes.of_shape shape with Some c -> Some (Static c) | None -> refuse "a function's result of no class (a bigint or a class instance)" position)
  in
  let recursive = match Call_graph.unit_of_binding graph binding with Some u -> graph.recursive_by_unit.(u) | None -> failwith "kava bug: a top-level function with no unit" in
  { func = i; name = definition.name; parameters; result; size = Inlining.source_size definition.statements; recursive; defined_at = definition.position }

let of_program (read : Kava_program.read) (facts : Program_facts.t) (counts : String_counts.t) (census : Trap_census.census) : (program, Facts_refusal.refusal) result =
  match
    let graph = Call_graph.of_program facts read.compilers_tree in
    let funcs = Program_facts.Binding_table.create 16 in
    List.iteri (fun i ((binding, _) as top) -> Program_facts.Binding_table.replace funcs binding (func_record graph i top)) (top_functions facts);
    let b = { facts; funcs; graph; sites = Program_facts.Node_table.create 64; locals = Program_facts.Binding_table.create 64; counts; census; next = 0; spans = 0; span_accesses = []; temporaries = []; blocks = []; breakables = []; returns = None; untyped_code = false } in
    let functions = Long_lists.map (function_body b) (top_functions facts) in
    let entry_calls = call_sites b read.compilers_tree.statements in
    opened b;
    let entry = closed b (statements b read.compilers_tree.statements) in
    let globals =
      List.filter_map
        (fun binding -> if Constant_bindings.top_constant facts.constant_bindings binding <> None then None else Program_facts.Binding_table.find_opt b.locals binding)
        (List.sort (fun x y -> compare (Binding.to_int x) (Binding.to_int y)) (Global_uses.named facts.global_uses))
    in
    { functions; entry; entry_size = Inlining.source_size read.compilers_tree.statements; entry_calls; globals; traps = census.order }
  with
  | program -> Ok program
  | exception Facts_refusal.Refused r -> Error r
