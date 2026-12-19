open Ast
open Refusals

type whole = Int of Ir.integer | Known of int64

type _ lowering = Integers : whole lowering | Booleans : Ir.boolean lowering | References : Ir.reference lowering | Doubles : Ir.double lowering

type value = Value : 'r lowering * 'r -> value

type local = Integer_local of Ir.integer | Boolean_local of Ir.boolean | Reference_local of Ir.reference | Double_local of Ir.double

type loop = { exit_label : Ir.label; continue_label : Ir.label option }

type callee = { label : string; parameters : Ir.register_class list; result : Ir.register_class option }

type global = { word : string; class_of : Ir.register_class }

type part = Entry | Function_body of { result : Ir.register_class option }

type context = {
  ir : Ir.t;
  part : part;
  inlining : Inlining.t;
  mutable context : Inlining.context;
  mutable copy_exit : (Ir.label * Ir.register option) option;
  functions : (int, callee) Hashtbl.t;
  globals : (int, global) Hashtbl.t;
  facts : Program_facts.t;
  census : Trap_census.census;
  carried : Constant_bindings.carried;
  locals : (int, local) Hashtbl.t;
  mutable loops : loop list;
  mutable depth : int;
  mutable place : Lexer.source_position option;
  proved_items : Ir.integer Counted_tree.Key_table.t;
  bodies : (int, Counted_tree.function_body) Hashtbl.t;
  temporaries : (int, Ir.reference) Hashtbl.t;
  holds : (int, Ir.reference) Hashtbl.t;
}

let budget : If_conversion.budget = { light_truths = (function Value_kind.Boolean | Integer -> true | _ -> false); guarded_reads = false }

(* debt q283: if-conversion reads constants' kinds by binding until it is a fact on the tree (column 0, commit 7) *)
let constant_kind ctx binding =
  Option.map (fun (c : Constant_bindings.constant) -> c.kind) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding)

let kava_bug what = failwith ("x86 bug: " ^ what)

let place ctx label =
  if Ir.is_open ctx.ir then Ir.terminate ctx.ir (Ir.Jump label);
  Ir.place ctx.ir label ~depth:ctx.depth

let ended ctx terminator =
  Ir.terminate ctx.ir terminator;
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:ctx.depth

let as_integer ctx (w : whole) : Ir.integer = match w with Int r -> r | Known n -> Ir.constant ctx.ir n

let widened ctx (w : whole) : Ir.double =
  match w with Int r -> Ir.double_of_integer ctx.ir r | Known n -> Ir.double_constant ctx.ir (Int64.to_float n)

let of_value : type r. r lowering -> value -> r =
 fun l v ->
  match v with
  | Value (k, x) -> (
      match l, k with
      | Integers, Integers -> x
      | Booleans, Booleans -> x
      | References, References -> x
      | Doubles, Doubles -> x
      | _ -> kava_bug "a value of another class than its table's")

let registered : type r. context -> r lowering -> r -> Ir.register =
 fun ctx l v ->
  match l with
  | Integers -> Integer_register (as_integer ctx v)
  | Booleans -> Boolean_register v
  | References -> Reference_register v
  | Doubles -> Double_register v

let value_register ctx (c : Ir.register_class) (v : value) : Ir.register =
  match c with
  | Integer_class -> registered ctx Integers (of_value Integers v)
  | Boolean_class -> Boolean_register (of_value Booleans v)
  | Reference_class -> Reference_register (of_value References v)
  | Double_class -> Double_register (of_value Doubles v)

let of_register (r : Ir.register) : value =
  match r with
  | Integer_register r -> Value (Integers, Int r)
  | Boolean_register r -> Value (Booleans, r)
  | Reference_register r -> Value (References, r)
  | Double_register r -> Value (Doubles, r)

let local_of_register (r : Ir.register) : local =
  match r with
  | Integer_register r -> Integer_local r | Boolean_register r -> Boolean_local r | Reference_register r -> Reference_local r
  | Double_register r -> Double_local r

let register_variable ctx (c : Ir.register_class) : Ir.register =
  match c with
  | Integer_class -> Integer_register (Ir.integer_variable ctx.ir)
  | Boolean_class -> Boolean_register (Ir.boolean_variable ctx.ir)
  | Reference_class -> Reference_register (Ir.reference_variable ctx.ir)
  | Double_class -> Double_register (Ir.double_variable ctx.ir)

let moved_into ctx (r : Ir.register) (v : value) =
  match r with
  | Integer_register r -> (
      match of_value Integers v with Known n -> ignore (Ir.constant ~into:r ctx.ir n) | Int d -> Ir.move ctx.ir r d)
  | Boolean_register r -> Ir.boolean_move ctx.ir r (of_value Booleans v)
  | Reference_register r -> Ir.reference_move ctx.ir r (of_value References v)
  | Double_register r -> Ir.double_move ctx.ir r (of_value Doubles v)

let rec item_layout (item : Classes.t) : (Ir.item_layout * Ir.register_class) option =
  match item with
  | Integer I64 -> Some (Word, Integer_class)
  | Number -> Some (Word, Double_class)
  | Text -> Some (Word, Reference_class)
  | Boolean -> Some (Byte, Boolean_class)
  | Array inner -> Option.map (fun _ -> (Ir.Word, Ir.Reference_class)) (item_layout inner)
  | Integer I32 | Record _ | Map _ | Set _ -> None

let lays_out (shape : Kava_types.shape) : bool = match Classes.of_shape shape with Some c -> item_layout c <> None | None -> false

let class_of_kind (k : Value_kind.t option) : Ir.register_class option =
  match k with
  | Some Value_kind.Integer -> Some Integer_class
  | Some Value_kind.Boolean -> Some Boolean_class
  | Some Value_kind.Text -> Some Reference_class
  | Some Value_kind.Number -> Some Double_class
  | Some (Value_kind.Array item) when lays_out item -> Some Reference_class
  | _ -> None

let class_of_class (c : Classes.t) : Ir.register_class option =
  match c with
  | Integer _ -> Some Integer_class
  | Boolean -> Some Boolean_class
  | Text -> Some Reference_class
  | Number -> Some Double_class
  | Array item when item_layout item <> None -> Some Reference_class
  | Array _ | Record _ | Map _ | Set _ -> None

let array_layout (a : Counted_tree.array) : Ir.item_layout * Ir.register_class =
  match item_layout a.form.items with
  | Some l -> l
  | None -> refuse "an array of items other than i64s, numbers, strings, booleans or such arrays" a.position

let fits_int32 (n : int64) : bool = Int64.compare n (Int64.of_int32 Int32.min_int) >= 0 && Int64.compare n (Int64.of_int32 Int32.max_int) <= 0

let as_source ctx (v : whole) : Ir.source =
  match v with Known n when fits_int32 n -> Ir.Immediate (Int64.to_int32 n) | _ -> Ir.Register (as_integer ctx v)

let variable : type r. context -> r lowering -> r * (r -> unit) =
 fun ctx l ->
  match l with
  | Integers -> let d = Ir.integer_variable ctx.ir in (Int d, fun w -> Ir.move ctx.ir d (as_integer ctx w))
  | Booleans -> let d = Ir.boolean_variable ctx.ir in (d, Ir.boolean_move ctx.ir d)
  | References -> let d = Ir.reference_variable ctx.ir in (d, Ir.reference_move ctx.ir d)
  | Doubles -> let d = Ir.double_variable ctx.ir in (d, Ir.double_move ctx.ir d)

let copied : type r. context -> r lowering -> r -> r =
 fun ctx l v ->
  match l, v with
  | Integers, Known _ -> v
  | _ ->
      let d, assign = variable ctx l in
      assign v;
      d

let kept ctx l v ~(later : bool) = if later then copied ctx l v else v

let copied_value ctx (v : value) : value = match v with Value (l, x) -> Value (l, copied ctx l x)

let writes_later (arguments : Counted_tree.value list) : bool list =
  snd (List.fold_left (fun (seen, laters) argument -> (seen || Counted_tree.value_writes argument, seen :: laters)) (false, []) (List.rev arguments))

let overflow_message ctx trap =
  match ctx.census.messages trap with Trap_texts.Overflow_message s -> s | _ -> kava_bug "an overflow trap with no overflow message"

let zero_message ctx trap =
  match ctx.census.messages trap with
  | Trap_texts.Remainder_messages { zero } -> zero
  | _ -> kava_bug "a remainder trap with no remainder message"

let is_operation_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap ((Trap.Overflow | Trap.Remainder), _) -> true | _ -> false
let is_compound_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Compound _, _) -> true | _ -> false
let is_step_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Stepped _, _) -> true | _ -> false

let arithmetic_operation (operator : binary_operator) : Ir.arithmetic option =
  match operator with Add -> Some Ir.Add | Subtract -> Some Ir.Subtract | Multiply -> Some Ir.Multiply | _ -> None

let bitwise_operation (operator : binary_operator) : Ir.bitwise option =
  match operator with
  | Bit_and -> Some Ir.And | Bit_or -> Some Ir.Or | Bit_exclusive_or -> Some Ir.Exclusive_or
  | Shift_left -> Some Ir.Shift_left | Shift_right -> Some Ir.Shift_right | Shift_right_unsigned -> Some Ir.Shift_right_unsigned
  | _ -> None

let ir_comparison (operator : binary_operator) : Ir.comparison =
  match operator with
  | Strict_equal -> Equal | Strict_not_equal -> Unequal | Less -> Less | Less_or_equal -> Less_or_equal
  | Greater -> Greater | Greater_or_equal -> Greater_or_equal
  | _ -> kava_bug "a comparison of no comparing operator"

let plain ?into ctx (operator : binary_operator) a b position : whole =
  match arithmetic_operation operator, operator with
  | Some op, _ -> Int (Ir.arithmetic ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None, Remainder -> Int (Ir.remainder ?into ctx.ir (as_integer ctx a) (as_integer ctx b))
  | None, _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)

let integer_operation ?into ctx (operator : binary_operator) a b position ~is_wanted : whole =
  match bitwise_operation operator with
  | Some op -> Int (Ir.bitwise ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None -> (
      match Trap_census.found ctx.census position ~is_wanted with
      | None -> plain ?into ctx operator a b position
      | Some trap when not (Trap_census.is_written ctx.census trap (Some operator)) ->
          Trap_census.recorded ctx.census trap Trap_census.Elided;
          plain ?into ctx operator a b position
      | Some trap -> (
          let integer_type = Trap_census.trap_integer_type trap in
          match operator, integer_type with
          | (Add | Subtract), _ | Multiply, I32 ->
              let d = Ir.arithmetic ?into ctx.ir (Option.get (arithmetic_operation operator)) (as_integer ctx a) (as_source ctx b) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, integer_type));
              Int d
          | Multiply, I64 -> Int (Ir.checked_product ?into ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (as_integer ctx a) (as_source ctx b))
          | Remainder, _ ->
              let divisor = as_integer ctx b in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(zero_message ctx trap) (Zero divisor);
              Int (Ir.remainder ?into ctx.ir (as_integer ctx a) divisor)
          | _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)))

let binding_value ctx binding position : value =
  let constant = Constant_bindings.carried_now ctx.carried binding in
  match constant, Option.bind constant Constant_bindings.number with
  | Some { literal = Boolean b; kind = Value_kind.Boolean }, _ -> Value (Booleans, Ir.boolean_constant ctx.ir b)
  | Some { literal = Text s; _ }, _ -> Value (References, Ir.text_constant ctx.ir s)
  | _, Some (Value_kind.Integer, v) -> Value (Integers, Known (Int64.of_float v))
  | _, Some (Value_kind.Number, v) -> Value (Doubles, Ir.double_constant ctx.ir v)
  | _, Some _ -> refuse "a number (f64)" (Some position)
  | _, None -> (
      match Hashtbl.find_opt ctx.locals (Binding.to_int binding), Hashtbl.find_opt ctx.globals (Binding.to_int binding) with
      | Some (Integer_local r), _ -> Value (Integers, Int r)
      | Some (Boolean_local r), _ -> Value (Booleans, r)
      | Some (Reference_local r), _ -> Value (References, r)
      | Some (Double_local r), _ -> Value (Doubles, r)
      | None, Some g -> of_register (Ir.global_load ctx.ir g.class_of g.word)
      | None, None -> refuse "a binding of a kind other than an integer or a boolean" (Some position))

let read ctx l binding position = of_value l (binding_value ctx binding position)

let integer_variable ctx binding : Ir.integer option =
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with Some (Integer_local r) -> Some r | _ -> None

let own_copy ctx r =
  let k = Ir.reference_variable ctx.ir in
  Ir.reference_move ctx.ir k r;
  k

let temporary_kept ctx (Counted_tree.Temporary t) r = Hashtbl.replace ctx.temporaries t r

let hold_kept ctx (Counted_tree.Hold h) r = Hashtbl.replace ctx.holds h r

let temporaries_dropped ctx (dropped : Counted_tree.temporary list) =
  List.iter
    (fun (Counted_tree.Temporary t) ->
      match Hashtbl.find_opt ctx.temporaries t with
      | Some r ->
          Ir.text_dropped ctx.ir r;
          Hashtbl.remove ctx.temporaries t
      | None -> ())
    dropped

let released ctx (holds : Counted_tree.hold list) =
  List.iter (fun (Counted_tree.Hold h) -> Option.iter (Ir.text_dropped ctx.ir) (Hashtbl.find_opt ctx.holds h)) holds

let holds_left ctx (holds : Counted_tree.hold list) =
  released ctx holds;
  List.iter (fun (Counted_tree.Hold h) -> Hashtbl.remove ctx.holds h) holds

let counted ctx ({ shares; kept } : Counted_tree.counted) (r : Ir.reference) =
  if shares then Ir.text_shared ctx.ir r;
  match kept with
  | Given_to_its_place -> ()
  | Until_statement_end t -> temporary_kept ctx t (own_copy ctx r)
  | Until_scope_end h -> hold_kept ctx h (own_copy ctx r)

let text_item ctx items i layout : Ir.reference =
  match Ir.item_load ctx.ir Reference_class items i layout with
  | Reference_register r -> r
  | _ -> kava_bug "a string item read into another class"

let item_stored ctx ~is_text items i r layout =
  let old = if is_text then Some (text_item ctx items i layout) else None in
  Ir.item_store ctx.ir items i r layout;
  Option.iter (Ir.text_dropped ctx.ir) old

let stored ?(old_dropped = false) ctx l binding v position =
  let v = Value (l, v) in
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
  | Some (Integer_local r) -> (
      match of_value Integers v with
      | Known n -> ignore (Ir.constant ~into:r ctx.ir n)
      | Int d when Ir.integer_number d = Ir.integer_number r -> ()
      | Int d -> Ir.move ctx.ir r d)
  | Some (Boolean_local r) -> Ir.boolean_move ctx.ir r (of_value Booleans v)
  | Some (Reference_local r) ->
      if old_dropped then Ir.text_dropped ctx.ir r;
      Ir.reference_move ctx.ir r (of_value References v)
  | Some (Double_local r) -> Ir.double_move ctx.ir r (of_value Doubles v)
  | None -> (
      match Hashtbl.find_opt ctx.globals (Binding.to_int binding) with
      | Some g when old_dropped ->
          let old = of_value References (of_register (Ir.global_load ctx.ir g.class_of g.word)) in
          Ir.global_store ctx.ir g.word (value_register ctx g.class_of v);
          Ir.text_dropped ctx.ir old
      | Some g -> Ir.global_store ctx.ir g.word (value_register ctx g.class_of v)
      | None -> refuse "a write to a binding X2 doesn't compile" (Some position))

let node_place (e : _ Counted_tree.node) : Lexer.source_position =
  match e.position with Some p -> p | None -> kava_bug "a node with no place"

let placed ctx (e : _ Counted_tree.node) = match e.position with Some p -> ctx.place <- Some p | None -> ()

let rec value ctx (v : Counted_tree.value) : value =
  match v with
  | Integer e -> Value (Integers, integer ctx e)
  | Number e -> Value (Doubles, number ctx e)
  | Boolean e -> Value (Booleans, boolean ctx e)
  | Text e -> Value (References, text ctx e)
  | Array e -> Value (References, array ctx e)
  | Effect _ -> refuse "a value of a function with no result" ctx.place

and discarded ctx (v : Counted_tree.value) =
  match v with Effect e -> effect_call ctx e | v -> ignore (value ctx v)

and effect_call ctx (e : Counted_tree.effect) =
  placed ctx e;
  match e.form with Effect_call { callee; arguments } -> ignore (call ctx e callee arguments)

and common : 'form 'r. context -> 'form Counted_tree.node -> 'r lowering -> (context -> 'form Counted_tree.node -> 'r) -> 'form Counted_tree.common -> 'r =
 fun ctx e l lower c ->
  match c with
  | Read { binding; _ } -> read ctx l binding (node_place e)
  | Write { place = { binding; _ }; value } ->
      let v = lower ctx value in
      stored ctx l binding v (node_place e);
      v
  | Call { callee; arguments } -> (
      match call ctx e callee arguments with Some r -> of_value l (of_register r) | None -> kava_bug "a call with no result read as a value")
  | Item { array = a; index } when Counted_tree.Key_table.mem ctx.proved_items e.key ->
      let layout, c = array_layout a in
      let i = as_integer ctx (integer ctx index) in
      of_value l (of_register (Ir.item_load ctx.ir c (Counted_tree.Key_table.find ctx.proved_items e.key) i layout))
  | Item { array = a; index } ->
      let layout, c = array_layout a in
      let r = kept ctx References (array ctx a) ~later:(Counted_tree.writes index) in
      let i = as_integer ctx (integer ctx index) in
      item_checked ctx (node_place e) ~stored:false r i;
      of_value l (of_register (Ir.item_load ctx.ir c (Ir.items_address ctx.ir r) i layout))
  | Store_item { array = a; index; value; old } when Counted_tree.Key_table.mem ctx.proved_items e.key ->
      let layout, c = array_layout a in
      let i = as_integer ctx (kept ctx Integers (integer ctx index) ~later:(Counted_tree.writes value)) in
      let r = value_register ctx c (Value (l, lower ctx value)) in
      item_stored ctx ~is_text:(old = Old_dropped) (Counted_tree.Key_table.find ctx.proved_items e.key) i r layout;
      of_value l (of_register r)
  | Store_item { array = a; index; value; old } ->
      let layout, c = array_layout a in
      let items = kept ctx References (array ctx a) ~later:(Counted_tree.writes index || Counted_tree.writes value) in
      let i = as_integer ctx (kept ctx Integers (integer ctx index) ~later:(Counted_tree.writes value)) in
      let r = value_register ctx c (Value (l, lower ctx value)) in
      item_checked ctx (node_place e) ~stored:true items i;
      let at_length = Ir.compare ctx.ir Equal i (Register (Ir.array_length ctx.ir items)) in
      let push_label = Ir.new_label ctx.ir and store_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (at_length, push_label, store_label));
      Ir.place ctx.ir push_label ~depth:ctx.depth;
      Ir.array_push ctx.ir items r layout;
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir store_label ~depth:ctx.depth;
      item_stored ctx ~is_text:(old = Old_dropped) (Ir.items_address ctx.ir items) i r layout;
      place ctx done_label;
      of_value l (of_register r)
  | Conditional { test; arms } -> conditional ctx e l lower test arms

and call : 'form. context -> 'form Counted_tree.node -> Counted_tree.func -> Counted_tree.value list -> Ir.register option =
 fun ctx e callee arguments ->
  match Hashtbl.find_opt ctx.functions callee.func with
  | None -> kava_bug "a call of a function with no callee"
  | Some f -> (
      if List.length arguments <> List.length f.parameters then refuse "a call with other than one argument for each parameter" (Some (node_place e));
      (* debt q283: inlining reads constants by binding until x86 decides it over the tree (column 0, commit 9) *)
      let read_literal b = Option.map (fun (c : Constant_bindings.constant) -> c.literal) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried b) in
      match Counted_tree.inlining_plan ctx.inlining ~context:ctx.context ~in_start:(ctx.part = Entry) ~read_literal e callee.binding with
      | Some plan -> inlined ctx f callee plan arguments
      | None -> called ctx f arguments)

and integer ctx (e : Counted_tree.integer) : whole =
  placed ctx e;
  match e.form with
  | Integer_constant n -> Known n
  | Integer_common c -> common ctx e Integers integer c
  | Negated operand -> (
      let x = integer ctx operand in
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Negated, _) -> true | _ -> false in
      match Trap_census.found ctx.census (node_place e) ~is_wanted with
      | Some trap when Trap_census.is_written ctx.census trap None ->
          let d = Ir.negated ctx.ir (as_integer ctx x) in
          Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, Trap_census.trap_integer_type trap));
          Int d
      | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Elided; Int (Ir.negated ctx.ir (as_integer ctx x))
      | None -> Int (Ir.negated ctx.ir (as_integer ctx x)))
  | Bit_not operand -> Int (Ir.bit_not ctx.ir (as_integer ctx (integer ctx operand)))
  | Arithmetic (operator, left, right) ->
      let a = kept ctx Integers (integer ctx left) ~later:(Counted_tree.writes right) in
      let b = integer ctx right in
      integer_operation ctx operator a b (node_place e) ~is_wanted:is_operation_trap
  | Integer_compound { place = { binding; _ }; operator; value } ->
      let current = kept ctx Integers (read ctx Integers binding (node_place e)) ~later:(Counted_tree.writes value) in
      let v = integer ctx value in
      let result = integer_operation ?into:(integer_variable ctx binding) ctx operator current v (node_place e) ~is_wanted:is_compound_trap in
      stored ctx Integers binding result (node_place e);
      result
  | Integer_step { place = { binding; _ }; step; fixity } ->
      let current = read ctx Integers binding (node_place e) in
      let before = match fixity with Postfix -> Some (copied ctx Integers current) | Prefix -> None in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let after = integer_operation ?into:(integer_variable ctx binding) ctx operator current (Known 1L) (node_place e) ~is_wanted:is_step_trap in
      stored ctx Integers binding after (node_place e);
      (match before with Some b -> b | None -> after)
  | Text_length t -> Int (Ir.text_length ctx.ir (text ctx t))
  | Array_length a ->
      ignore (array_layout a);
      Int (Ir.array_length ctx.ir (array ctx a))
  | Pushed { array = a; value = v } ->
      let layout, c = array_layout a in
      let r = kept ctx References (array ctx a) ~later:(Counted_tree.value_writes v) in
      Ir.array_push ctx.ir r (value_register ctx c (value ctx v)) layout;
      Int (Ir.array_length ctx.ir r)
  | Divided { floored; left; right; at } -> divided ctx ~floored left right at
  | Wrapped { value = a; at } ->
      (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Integer_trap (Wrapped, _) -> true | _ -> false) with
       | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Kept
       | None -> kava_bug "a wrapI32 with no trap proved");
      Int (Ir.low_word ctx.ir (as_integer ctx (integer ctx a)))
  | Converted { width; source; at } -> (
      let is_converted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Converted, _) -> true | _ -> false in
      let messages trap =
        match ctx.census.messages trap with
        | Trap_texts.Conversion_message { before; after } -> (before, after)
        | _ -> kava_bug "a conversion trap with no conversion message"
      in
      match Trap_census.found ctx.census at ~is_wanted:is_converted, source with
      | Some trap, Text_number s ->
          let v = Ir.number_of_text ctx.ir (text ctx s) in
          let before, after = messages trap in
          Ir.converted_branch ctx.ir ctx.census trap ~before ~after v width;
          Int v
      | Some trap, Integer_source a ->
          let v = as_integer ctx (integer ctx a) in
          let before, after = messages trap in
          Ir.converted_branch ctx.ir ctx.census trap ~before ~after v width;
          Int v
      | Some trap, Number_source a ->
          let v = number ctx a in
          let before, after = messages trap in
          Int (Ir.converted_number ctx.ir ctx.census trap ~before ~after v width)
      | None, _ -> (
          (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
           | Some trap -> Trap_census.kept ctx.census trap
           | None -> ());
          match source with
          | Integer_source a -> integer ctx a
          | Number_source _ | Text_number _ -> refuse "a number (f64) operation" (Some at)))
  | Integer_math { name; arguments } -> math ctx name arguments (node_place e)

and number ctx (e : Counted_tree.number) : Ir.double =
  placed ctx e;
  match e.form with
  | Number_constant f -> Ir.double_constant ctx.ir f
  | Number_common c -> common ctx e Doubles number c
  | Widened i -> widened ctx (integer ctx i)
  | Number_negated operand -> Ir.double_negated ctx.ir (number ctx operand)
  | Number_arithmetic (Remainder, left, right) ->
      let a = kept ctx Doubles (number ctx left) ~later:(Counted_tree.writes right) in
      Ir.double_remainder ctx.ir a (number ctx right)
  | Number_arithmetic (operator, left, right) ->
      let a = kept ctx Doubles (number ctx left) ~later:(Counted_tree.writes right) in
      let b = number ctx right in
      Ir.double_arithmetic ctx.ir (double_operation operator) a b
  | Number_compound { place = { binding; _ }; operator; value } ->
      let current = kept ctx Doubles (read ctx Doubles binding (node_place e)) ~later:(Counted_tree.writes value) in
      let v = number ctx value in
      let result = match operator with Remainder -> Ir.double_remainder ctx.ir current v | _ -> Ir.double_arithmetic ctx.ir (double_operation operator) current v in
      stored ctx Doubles binding result (node_place e);
      result
  | Number_step { place = { binding; _ }; step; fixity } ->
      let current = read ctx Doubles binding (node_place e) in
      let before = match fixity with Postfix -> Some (copied ctx Doubles current) | Prefix -> None in
      let op : Ir.double_arithmetic = match step with Increment -> Double_add | Decrement -> Double_subtract in
      let after = Ir.double_arithmetic ctx.ir op current (Ir.double_constant ctx.ir 1.0) in
      stored ctx Doubles binding after (node_place e);
      (match before with Some b -> b | None -> after)
  | To_number { value = a; at } ->
      (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
       | Some trap -> Trap_census.kept ctx.census trap
       | None -> ());
      number ctx a
  | Number_math { name; arguments } -> math_number ctx name arguments (node_place e)

and double_operation (operator : binary_operator) : Ir.double_arithmetic =
  match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide

and boolean ctx (e : Counted_tree.boolean) : Ir.boolean =
  placed ctx e;
  match e.form with
  | Boolean_constant b -> Ir.boolean_constant ctx.ir b
  | Boolean_common c -> common ctx e Booleans boolean c
  | Not operand -> Ir.boolean_not ctx.ir (boolean ctx operand)
  | Integer_truth x -> Ir.compare ctx.ir Unequal (as_integer ctx (integer ctx x)) (Immediate 0l)
  | Number_truth x -> Ir.double_truth ctx.ir (number ctx x)
  | Text_truth x -> Ir.compare ctx.ir Unequal (Ir.text_length ctx.ir (text ctx x)) (Immediate 0l)
  | Compared c -> compared ctx c
  | Logical { operator; left; right } -> logical ctx e operator left right

and compared ctx (c : Counted_tree.compared) : Ir.boolean =
  match c with
  | Integers_compared (operator, left, right) ->
      let a = kept ctx Integers (integer ctx left) ~later:(Counted_tree.writes right) in
      let b = integer ctx right in
      Ir.compare ctx.ir (ir_comparison operator) (as_integer ctx a) (as_source ctx b)
  | Booleans_equal { equal; left; right } ->
      let a = kept ctx Booleans (boolean ctx left) ~later:(Counted_tree.writes right) in
      let same = Ir.boolean_equal ctx.ir a (boolean ctx right) in
      if equal then same else Ir.boolean_not ctx.ir same
  | Never_equal { unequal; left; right } ->
      discarded ctx left;
      discarded ctx right;
      Ir.boolean_constant ctx.ir unequal
  | Texts_compared (operator, left, right) -> (
      let a = kept ctx References (text ctx left) ~later:(Counted_tree.writes right) in
      let b = text ctx right in
      match operator with
      | Strict_equal -> Ir.texts_equal ctx.ir a b
      | Strict_not_equal -> Ir.boolean_not ctx.ir (Ir.texts_equal ctx.ir a b)
      | _ -> Ir.compare ctx.ir (ir_comparison operator) (Ir.text_order ctx.ir a b) (Immediate 0l))
  | Numbers_compared (operator, left, right) ->
      let a = kept ctx Doubles (number ctx left) ~later:(Counted_tree.writes right) in
      let b = number ctx right in
      Ir.double_compare ctx.ir (ir_comparison operator) a b

and text ctx (e : Counted_tree.text) : Ir.reference =
  placed ctx e;
  match e.form with
  | Constant_text s -> Ir.text_constant ctx.ir s
  | Text_common c -> common ctx e References text c
  | Counted (c, inner) ->
      let r = text ctx inner in
      counted ctx c r;
      r
  | Joined_text (left, right) ->
      let a = piece ctx left ~later:(Counted_tree.piece_writes right) in
      let b = piece ctx right in
      pieces_joined ctx a b
  | Template (first, pieces) ->
      let step acc (p, after) =
        let joined = pieces_joined ctx acc (piece ctx p) in
        if after = "" then (joined, true) else (pieces_joined ctx (joined, true) (Ir.text_constant ctx.ir after, false), true)
      in
      fst (List.fold_left step (Ir.text_constant ctx.ir first, false) pieces)
  | Text_of made -> fst (piece ctx (Made made))
  | Text_slice { text = t; from; upto } ->
      let end_writes (s : Counted_tree.slice_end) : bool = match s with Literal_end _ -> false | Integer_end x -> Counted_tree.writes x in
      let slice_end (s : Counted_tree.slice_end) : whole = match s with Literal_end n -> Known n | Integer_end x -> integer ctx x in
      let s = kept ctx References (text ctx t) ~later:(end_writes from || end_writes upto) in
      let a = as_integer ctx (kept ctx Integers (slice_end from) ~later:(end_writes upto)) in
      let b = as_integer ctx (slice_end upto) in
      Ir.text_slice ctx.ir s a b
  | Joined_items { array = a; separator } ->
      let r = kept ctx References (array ctx a) ~later:(Counted_tree.writes separator) in
      Ir.array_join ctx.ir r (text ctx separator)

and array ctx (e : Counted_tree.array) : Ir.reference =
  placed ctx e;
  match e.form.made with
  | Array_common c -> common ctx e References array c
  | Array_literal items ->
      let layout, c = array_layout e in
      let values = evaluated_in_order ctx items in
      let a = Ir.array_new ctx.ir ~count:(List.length values) layout in
      let stored_items = Ir.items_address ctx.ir a in
      List.iteri (fun k v -> Ir.item_store ctx.ir stored_items (Ir.constant ctx.ir (Int64.of_int k)) (value_register ctx c v) layout) values;
      a
  | Program_arguments -> Ir.program_arguments ctx.ir

and piece ?later ctx (p : Counted_tree.piece) : Ir.reference * bool =
  let later = later = Some true in
  match p with
  | Text_piece x -> (kept ctx References (text ctx x) ~later, false)
  | Made (Of_integer x) -> (Ir.integer_text ctx.ir (as_integer ctx (kept ctx Integers (integer ctx x) ~later)), true)
  | Made (Of_boolean x) -> (Ir.boolean_text ctx.ir (kept ctx Booleans (boolean ctx x) ~later), false)
  | Made (Of_number x) -> (number_text ctx (kept ctx Doubles (number ctx x) ~later), true)

and called ctx (f : callee) (arguments : Counted_tree.value list) : Ir.register option =
  let values = evaluated_in_order ctx arguments in
  let registers = Long_lists.map (fun (c, v) -> value_register ctx c v) (Long_lists.combine f.parameters values) in
  Ir.call ctx.ir f.label registers ~result:f.result
and inlined ctx (f : callee) (target : Counted_tree.func) (plan : Inlining.plan) (arguments : Counted_tree.value list) : Ir.register option =
  let body : Counted_tree.function_body =
    match Hashtbl.find_opt ctx.bodies target.func with Some b -> b | None -> kava_bug "an inlined function with no body in the counted tree"
  in
  let rec evaluated acc = function
    | [] -> List.rev acc
    | (((argument : Counted_tree.value), (p : Inlining.argument)), later) :: rest -> (
        match p with
        | Fresh ->
            let v = value ctx argument in
            evaluated ((p, Some (if later then copied_value ctx v else v)) :: acc) rest
        | Aliased _ | Constant _ -> evaluated ((p, None) :: acc) rest)
  in
  let values = evaluated [] (Long_lists.combine (Long_lists.combine arguments plan.arguments) (writes_later arguments)) in
  let classes = Array.of_list f.parameters and parameters = Array.of_list body.parameters in
  let carried_before = ref [] in
  let fresh_parameters = Hashtbl.create 8 in
  let bind i ((p : Inlining.argument), (value : value option)) =
    let parameter = parameters.(i) and c = classes.(i) in
    match p, value with
    | Aliased caller, _ -> (
        match Hashtbl.find_opt ctx.locals (Binding.to_int caller) with
        | Some local -> Hashtbl.replace ctx.locals (Binding.to_int parameter.binding) local
        | None -> kava_bug "an aliased argument that is no local")
    | Constant literal, _ ->
        let kind = match c with Integer_class -> Value_kind.Integer | Boolean_class -> Value_kind.Boolean | Reference_class -> Value_kind.Text | Double_class -> Value_kind.Number in
        carried_before := (parameter.binding, Constant_bindings.carried_now ctx.carried parameter.binding) :: !carried_before;
        Constant_bindings.carry ctx.carried parameter.binding { literal; kind }
    | Fresh, Some v ->
        Hashtbl.replace fresh_parameters (Binding.to_int parameter.binding) ();
        let r = register_variable ctx c in
        moved_into ctx r v;
        Hashtbl.replace ctx.locals (Binding.to_int parameter.binding) (local_of_register r)
    | Fresh, None -> kava_bug "a Fresh argument with no value"
  in
  List.iteri bind values;
  List.iter
    (fun ((parameter : Counted_tree.local), h) ->
      match Hashtbl.find_opt ctx.locals (Binding.to_int parameter.binding) with
      | Some (Reference_local r) when Hashtbl.mem fresh_parameters (Binding.to_int parameter.binding) ->
          Ir.text_shared ctx.ir r;
          hold_kept ctx h r
      | _ -> ())
    body.held_parameters;
  let result : Ir.register option = Option.map (register_variable ctx) f.result in
  let exit_label = Ir.new_label ctx.ir in
  let outer_context = ctx.context and outer_exit = ctx.copy_exit in
  ctx.context <- plan.context;
  ctx.copy_exit <- Some (exit_label, result);
  Trap_census.copy_entered ctx.census;
  block ctx body.body;
  Trap_census.copy_left ctx.census;
  ctx.context <- outer_context;
  ctx.copy_exit <- outer_exit;
  place ctx exit_label;
  List.iter (fun (b, before) -> match before with Some c -> Constant_bindings.carry ctx.carried b c | None -> Constant_bindings.dropped ctx.carried b) !carried_before;
  result

and divided ctx ~floored (a : Counted_tree.integer) (b : Counted_tree.integer) at : whole =
  let a = as_integer ctx (kept ctx Integers (integer ctx a) ~later:(Counted_tree.writes b)) in
  let b = as_integer ctx (integer ctx b) in
  let is_wanted (operation : Trap.operation) : bool =
    match operation with Trap.Integer_trap (Divided, _) -> not floored | Trap.Integer_trap (Floored, _) -> floored | _ -> false
  in
  match Trap_census.found ctx.census at ~is_wanted with
  | None -> kava_bug "a division with no trap proved"
  | Some trap when not (Trap_census.is_written ctx.census trap None) ->
      Trap_census.recorded ctx.census trap Trap_census.Elided;
      Int (Ir.quotient ctx.ir ~floored a b)
  | Some trap ->
      let tests = Trap_census.division_tests ctx.census trap in
      let overflow, zero =
        match ctx.census.messages trap with
        | Trap_texts.Division_messages { overflow; zero } -> (overflow, zero)
        | _ -> kava_bug "a division trap with no division messages"
      in
      let zero = if tests.zero_tested then Some zero else None and overflow = if tests.overflow_tested then Some overflow else None in
      Int (Ir.checked_quotient ctx.ir ctx.census trap ~floored ~zero ~overflow a b)

and evaluated_in_order ctx (arguments : Counted_tree.value list) : value list =
  Long_lists.map (fun (a, later) -> let v = value ctx a in if later then copied_value ctx v else v) (Long_lists.combine arguments (writes_later arguments))

and math ctx key (arguments : Counted_tree.integer list) position : whole =
  match key, Long_lists.map (of_value Integers) (evaluated_in_order ctx (Long_lists.map (fun a -> Counted_tree.Integer a) arguments)) with
  | ("min" | "max"), first :: rest ->
      let comparison : Ir.comparison = if key = "min" then Less else Greater in
      Int
        (List.fold_left
           (fun x y -> let y = as_integer ctx y in Ir.integer_select ctx.ir (Ir.compare ctx.ir comparison x (Register y)) ~yes:x ~no:y)
           (as_integer ctx first) rest)
  | ("floor" | "ceil" | "round" | "trunc"), [ a ] -> Int (as_integer ctx a)
  | "abs", [ a ] -> (
      let d = Ir.absolute ctx.ir (as_integer ctx a) in
      match Trap_census.found ctx.census position ~is_wanted:(function Trap.Integer_trap (Absolute, _) -> true | _ -> false) with
      | Some trap ->
          Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, Trap_census.trap_integer_type trap));
          Int d
      | None -> Int d)
  | "imul", [ a; b ] -> Int (Ir.wrapped_product ctx.ir (as_integer ctx a) (as_source ctx b))
  | _ -> refuse ("a call of Math." ^ key ^ " on integers") (Some position)

and math_number ctx key (arguments : Counted_tree.number list) position : Ir.double =
  let values = evaluated_in_order ctx (Long_lists.map (fun a -> Counted_tree.Number a) arguments) in
  let ir = ctx.ir in
  let word n = Ir.Register (Ir.constant ir n) in
  let bits x = Ir.double_bits ir x and of_bits b = Ir.double_of_bits ir b in
  let constant f = Ir.double_constant ir f in
  let magnitude x = of_bits (Ir.word_bitwise ir Word_and (bits x) (word Int64.max_int)) in
  let signed r x = of_bits (Ir.word_bitwise ir Word_or (bits r) (Register (Ir.word_bitwise ir Word_and (bits x) (word Int64.min_int)))) in
  let chosen test ~yes ~no =
    let r = Ir.double_variable ir in
    let y = Ir.new_label ir and n = Ir.new_label ir and after = Ir.new_label ir in
    Ir.terminate ir (Branch (test, y, n));
    Ir.place ir y ~depth:ctx.depth;
    Ir.double_move ir r (yes ());
    Ir.terminate ir (Jump after);
    Ir.place ir n ~depth:ctx.depth;
    Ir.double_move ir r (no ());
    Ir.terminate ir (Jump after);
    Ir.place ir after ~depth:ctx.depth;
    r
  in
  let truncated x =
    chosen (Ir.double_compare ir Less (magnitude x) (constant 4503599627370496.0))
      ~yes:(fun () -> signed (Ir.double_of_integer ir (Ir.integer_of_double ir x)) x)
      ~no:(fun () -> x)
  in
  let floored x = let t = truncated x in chosen (Ir.double_compare ir Greater t x) ~yes:(fun () -> Ir.double_arithmetic ir Double_subtract t (constant 1.0)) ~no:(fun () -> t) in
  let ceiled x = let t = truncated x in chosen (Ir.double_compare ir Less t x) ~yes:(fun () -> Ir.double_arithmetic ir Double_add t (constant 1.0)) ~no:(fun () -> t) in
  let rounded x =
    let r = floored x in
    let up = Ir.double_compare ir Greater_or_equal (Ir.double_arithmetic ir Double_subtract x r) (constant 0.5) in
    signed (chosen up ~yes:(fun () -> Ir.double_arithmetic ir Double_add r (constant 1.0)) ~no:(fun () -> r)) x
  in
  let picked a b =
    let either_nan = Ir.boolean_or ir (Ir.double_compare ir Unequal a a) (Ir.double_compare ir Unequal b b) in
    chosen either_nan
      ~yes:(fun () -> constant Float.nan)
      ~no:(fun () ->
        chosen (Ir.double_compare ir (if key = "min" then Less else Greater) a b)
          ~yes:(fun () -> a)
          ~no:(fun () ->
            chosen (Ir.double_compare ir Equal a b)
              ~yes:(fun () -> of_bits (Ir.word_bitwise ir (if key = "min" then Word_or else Word_and) (bits a) (Register (bits b))))
              ~no:(fun () -> b)))
  in
  match key, Long_lists.map (of_value Doubles) values with
  | "sqrt", [ a ] -> Ir.double_sqrt ir a
  | "abs", [ a ] -> magnitude a
  | "trunc", [ a ] -> truncated a
  | "floor", [ a ] -> floored a
  | "ceil", [ a ] -> ceiled a
  | "round", [ a ] -> rounded a
  | ("min" | "max"), first :: rest -> List.fold_left picked first rest
  | _ -> refuse ("a call of Math." ^ key ^ " on numbers") (Some position)

and item_checked ctx position ~stored a i =
  let operation : Trap.item_operation = if stored then Stored else Indexed in
  match Trap_census.found ctx.census position ~is_wanted:(fun op -> op = Trap.Item_trap operation) with
  | None -> kava_bug "an item's read or store with no trap proved"
  | Some trap ->
      let message = match ctx.census.messages trap with Trap_texts.Outside_message s -> s | _ -> kava_bug "an item trap with no outside message" in
      Ir.trap_branch ctx.ir ctx.census trap ~message (Item_outside { index = i; array = a; stored })

and pieces_joined ctx ((a, a_made) : Ir.reference * bool) ((b, b_made) : Ir.reference * bool) : Ir.reference =
  let joined = Ir.concatenated ctx.ir a b in
  if a_made then Ir.text_dropped ctx.ir a;
  if b_made then Ir.text_dropped ctx.ir b;
  joined

and number_text ctx (d : Ir.double) : Ir.reference =
  match Ir.call ctx.ir Number_text.name [ Double_register d ] ~result:(Some Reference_class) with
  | Some (Reference_register r) -> r
  | _ -> kava_bug "rt.number_text with no string"

and parted : 'run 'lowered. context -> (context -> 'run -> 'lowered) -> 'run Counted_tree.part -> 'lowered =
 fun ctx lower p ->
  let v = lower ctx p.run in
  temporaries_dropped ctx p.then_dropped;
  v

and part_value ctx (p : Counted_tree.value Counted_tree.part) : value = parted ctx value p

and logical ctx (e : Counted_tree.boolean) operator (left : Counted_tree.boolean) (right : Counted_tree.boolean Counted_tree.part) : Ir.boolean =
  match Counted_tree.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~kind:Value_kind.Boolean e with
  | Combined ->
      let l = kept ctx Booleans (boolean ctx left) ~later:(Counted_tree.writes right.run) in
      let r = parted ctx boolean right in
      if operator = And then Ir.boolean_and ctx.ir l r else Ir.boolean_or ctx.ir l r
  | Guarded_read -> refuse "a guarded item read (arrays: X3)" e.position
  | Branch | Integer_of_test _ | Selected ->
      let result = Ir.boolean_variable ctx.ir in
      let l = boolean ctx left in
      Ir.boolean_move ctx.ir result l;
      let right_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (if operator = And then Branch (l, right_label, done_label) else Branch (l, done_label, right_label));
      Ir.place ctx.ir right_label ~depth:ctx.depth;
      Ir.boolean_move ctx.ir result (parted ctx boolean right);
      place ctx done_label;
      result

and conditional : type form r. context -> form Counted_tree.node -> r lowering -> (context -> form Counted_tree.node -> r) -> Counted_tree.boolean -> form Counted_tree.arms -> r =
 fun ctx e l lower test arms ->
  let kind : Value_kind.t = match l with Integers -> Integer | Booleans -> Boolean | References -> Text | Doubles -> Number in
  let plan = Counted_tree.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~kind e in
  let branched (yes : _ Counted_tree.part) (no : _ Counted_tree.part) =
    let t = boolean ctx test in
    let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
    Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
    let result, assign = variable ctx l in
    Ir.place ctx.ir yes_label ~depth:ctx.depth;
    assign (parted ctx lower yes);
    Ir.terminate ctx.ir (Jump done_label);
    Ir.place ctx.ir no_label ~depth:ctx.depth;
    assign (parted ctx lower no);
    place ctx done_label;
    result
  in
  match l, arms, plan with
  | _, Branched (yes, no), _ -> branched yes no
  | Doubles, Selectable (yes, no), _ | _, Selectable (yes, no), (Branch | Combined | Guarded_read) ->
      branched { run = yes; then_dropped = [] } { run = no; then_dropped = [] }
  | Integers, Selectable _, Integer_of_test { negated } -> Int (Ir.integer_of_boolean ctx.ir (tested ctx test ~negated))
  | Booleans, Selectable _, Integer_of_test { negated } -> (tested ctx test ~negated : Ir.boolean)
  | References, Selectable _, Integer_of_test _ -> kava_bug "a string conditional planned as an integer of its test"
  | Integers, Selectable (yes, no), Selected ->
      let t = boolean ctx test in
      let y = as_integer ctx (lower ctx yes) in
      let n = as_integer ctx (lower ctx no) in
      Int (Ir.integer_select ctx.ir t ~yes:y ~no:n)
  | References, Selectable (yes, no), Selected ->
      let t = boolean ctx test in
      let y = lower ctx yes in
      Ir.reference_select ctx.ir t ~yes:y ~no:(lower ctx no)
  | Booleans, Selectable (yes, no), Selected ->
      let t = boolean ctx test in
      let y = lower ctx yes in
      Ir.boolean_select ctx.ir t ~yes:y ~no:(lower ctx no)

and tested ctx test ~negated =
  let t = boolean ctx test in
  if negated then Ir.boolean_not ctx.ir t else t

and declared ctx (declared_local : Counted_tree.local) (initial : Counted_tree.value Counted_tree.part) (held : Counted_tree.hold option) position =
  let binding = declared_local.binding in
      match Option.bind declared_local.cls class_of_class with
      | Some _ when Hashtbl.mem ctx.globals (Binding.to_int binding) -> (
          match part_value ctx initial with Value (l, v) -> stored ctx l binding v position)
      | Some Integer_class ->
          let v = of_value Integers (part_value ctx initial) in
          let r = Ir.integer_variable ctx.ir in
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Integer_local r);
          stored ctx Integers binding v position
      | Some Boolean_class ->
          let v = part_value ctx initial in
          let r = Ir.boolean_variable ctx.ir in
          Ir.boolean_move ctx.ir r (of_value Booleans v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Boolean_local r)
      | Some Reference_class ->
          let v = value ctx initial.run in
          let r = Ir.reference_variable ctx.ir in
          Ir.reference_move ctx.ir r (of_value References v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Reference_local r);
          Option.iter (fun h -> hold_kept ctx h r) held;
          temporaries_dropped ctx initial.then_dropped
      | Some Double_class ->
          let v = part_value ctx initial in
          let r = Ir.double_variable ctx.ir in
          Ir.double_move ctx.ir r (of_value Doubles v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Double_local r)
      | None -> refuse "a binding of a kind other than an integer, a boolean, a string, a number or an array of them" (Some position)

and effect ctx (p : Counted_tree.value Counted_tree.part) =
  let run : Counted_tree.value =
    match p.run with
    | Integer ({ form = Integer_step s; _ } as e) -> Integer { e with form = Integer_step { s with fixity = Prefix } }
    | Number ({ form = Number_step s; _ } as e) -> Number { e with form = Number_step { s with fixity = Prefix } }
    | v -> v
  in
  discarded ctx run;
  temporaries_dropped ctx p.then_dropped

and loop_at ctx index : loop =
  match List.filteri (fun i _ -> i = index) ctx.loops with l :: _ -> l | [] -> kava_bug "an exit past every loop"

and block ctx (b : Counted_tree.block) =
  List.iter (statement ctx) b.statements;
  holds_left ctx b.holds

and statement ctx (s : Counted_tree.statement) =
  match s with
  | Print p ->
      Ir.print_line ctx.ir (text ctx p.run);
      temporaries_dropped ctx p.then_dropped
  | Run p -> effect ctx p
  | Declare { local; value; held; position } -> declared ctx local value held position
  | Text_write { place = { binding; _ }; value; old; position } -> stored ~old_dropped:(old = Old_dropped) ctx References binding (parted ctx text value) position
  | Text_append { place = { binding; _ }; right; then_dropped; append = In_place; position } ->
      let current = kept ctx References (read ctx References binding position) ~later:(Counted_tree.piece_writes right) in
      let added, made = piece ctx right in
      let appended = Ir.text_appended ctx.ir current added in
      if made then Ir.text_dropped ctx.ir added;
      stored ctx References binding appended position;
      temporaries_dropped ctx then_dropped
  | Text_append { place = { binding; _ }; right; then_dropped; append = Joined { old_held; old }; position } ->
      let current = kept ctx References (read ctx References binding position) ~later:(Counted_tree.piece_writes right) in
      if old_held then Ir.text_shared ctx.ir current;
      let joined = pieces_joined ctx (current, false) (piece ctx right) in
      if old_held then Ir.text_dropped ctx.ir current;
      stored ~old_dropped:(old = Old_dropped) ctx References binding joined position;
      temporaries_dropped ctx then_dropped
  | If { test; yes; no; key } -> (
      let is_target_local binding : bool = Hashtbl.mem ctx.locals (Binding.to_int binding) in
      match Counted_tree.planned_step ctx.facts ~constant_kind:(constant_kind ctx) ~is_target_local key, yes.statements with
      | Test_added, [ Run { run = Integer { form = Integer_step { place = { binding; _ }; step; _ }; position = Some position; _ }; _ } ] ->
          let c = Ir.integer_of_boolean ctx.ir (parted ctx boolean test) in
          let current = read ctx Integers binding position in
          let operator = match step with Increment -> Add | Decrement -> Subtract in
          stored ctx Integers binding (integer_operation ?into:(integer_variable ctx binding) ctx operator current (Int c) position ~is_wanted:is_step_trap) position
      | _ ->
          let t = parted ctx boolean test in
          let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
          Ir.place ctx.ir yes_label ~depth:ctx.depth;
          block ctx yes;
          Ir.terminate ctx.ir (Jump done_label);
          Ir.place ctx.ir no_label ~depth:ctx.depth;
          block ctx no;
          place ctx done_label)
  | Loop { test_first; body; update; test_after; key; _ } -> loop ctx key ~test_first ~body ~update ~test_after
  | Items { array = array_of; item; item_held; body; _ } ->
      let layout, c = array_layout array_of.run in
      let a = Ir.reference_variable ctx.ir in
      Ir.reference_move ctx.ir a (parted ctx array array_of);
      let i = Ir.integer_variable ctx.ir in
      ignore (Ir.constant ~into:i ctx.ir 0L);
      let top = Ir.new_label ctx.ir and body_label = Ir.new_label ctx.ir and continue_label = Ir.new_label ctx.ir and exit_label = Ir.new_label ctx.ir in
      ctx.depth <- ctx.depth + 1;
      place ctx top;
      let more = Ir.compare ctx.ir Less i (Register (Ir.array_length ctx.ir a)) in
      Ir.terminate ctx.ir (Branch (more, body_label, exit_label));
      Ir.place ctx.ir body_label ~depth:ctx.depth;
      let loaded = Ir.item_load ctx.ir c (Ir.items_address ctx.ir a) i layout in
      ctx.loops <- { exit_label; continue_label = Some continue_label } :: ctx.loops;
      (match item_held with
       | Some h ->
           let r = own_copy ctx (of_value References (of_register loaded)) in
           Ir.text_shared ctx.ir r;
           hold_kept ctx h r;
           Hashtbl.replace ctx.locals (Binding.to_int item.binding) (Reference_local r)
       | None -> Hashtbl.replace ctx.locals (Binding.to_int item.binding) (local_of_register loaded));
      block ctx body;
      ctx.loops <- List.tl ctx.loops;
      place ctx continue_label;
      ignore (Ir.arithmetic ~into:i ctx.ir Add i (Immediate 1l));
      Ir.terminate ctx.ir (Jump top);
      ctx.depth <- ctx.depth - 1;
      Ir.place ctx.ir exit_label ~depth:ctx.depth
  | Switch { switched = s; _ } -> switched ctx s
  | Scope b -> block ctx b
  | Leave { exit = Break_to i; releases } ->
      released ctx releases;
      ended ctx (Jump (loop_at ctx i).exit_label)
  | Leave { exit = Continue_to i; releases } -> (
      released ctx releases;
      match (loop_at ctx i).continue_label with Some c -> ended ctx (Jump c) | None -> kava_bug "a continue to a switch")
  | Return { value; releases } -> (
      match ctx.copy_exit, ctx.part with
      | Some (exit, result), _ ->
          (match result, value with
           | Some r, Some p -> moved_into ctx r (part_value ctx p)
           | None, Some p -> effect ctx p
           | _, None -> ());
          released ctx releases;
          ended ctx (Jump exit)
      | None, Function_body { result = None } ->
          Option.iter (effect ctx) value;
          released ctx releases;
          ended ctx (Return None)
      | None, Function_body { result = Some c } -> (
          match value with
          | Some p ->
              let r = value_register ctx c (part_value ctx p) in
              released ctx releases;
              ended ctx (Return (Some r))
          | None -> refuse "an expression other than an integer's or a boolean's" ctx.place)
      | None, Entry -> kava_bug "a return at the top level")

and limit_read ctx (limit : Counted_tree.limit) position : whole =
  match limit with
  | Constant_limit n -> Known n
  | Local_limit binding -> read ctx Integers binding position
  | Length_limit binding -> Int (Ir.array_length ctx.ir (read ctx References binding position))

and loop ctx (key : Counted_tree.statement_key) ~test_first ~body ~update ~test_after =
  match if Counted_tree.Key_table.length ctx.proved_items = 0 then Counted_tree.loop_span ~lays_out ctx.facts key else None with
  | None -> loop_placed ctx ~test_first ~body ~update ~test_after
  | Some plan ->
      let position = match plan.span_at with Some p -> p | None -> kava_bug "a proved loop with no place" in
      let checked_label = Ir.new_label ctx.ir and fast_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      let tested_next c =
        let next = Ir.new_label ctx.ir in
        Ir.terminate ctx.ir (Branch (c, next, checked_label));
        Ir.place ctx.ir next ~depth:ctx.depth
      in
      tested_next (Ir.compare ctx.ir Greater_or_equal (as_integer ctx (read ctx Integers plan.index position)) (Immediate 0l));
      List.iter
        (fun a ->
          let length = Ir.array_length ctx.ir (read ctx References a position) in
          tested_next (Ir.compare ctx.ir Less_or_equal (as_integer ctx (limit_read ctx plan.limit position)) (Register length)))
        plan.arrays;
      place ctx fast_label;
      let items = Long_lists.map (fun a -> (a, Ir.items_address ctx.ir (read ctx References a position))) plan.arrays in
      List.iter
        (fun (access, a) -> Counted_tree.Key_table.replace ctx.proved_items access (snd (List.find (fun (b, _) -> Binding.compare a b = 0) items)))
        plan.accesses;
      Trap_census.copy_entered ctx.census;
      loop_placed ctx ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.census;
      Counted_tree.Key_table.reset ctx.proved_items;
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir checked_label ~depth:ctx.depth;
      loop_placed ctx ~test_first ~body ~update ~test_after;
      place ctx done_label

and loop_placed ctx ~test_first ~body ~update ~test_after =
  let top = Ir.new_label ctx.ir and continue_label = Ir.new_label ctx.ir and exit_label = Ir.new_label ctx.ir in
  ctx.depth <- ctx.depth + 1;
  place ctx top;
  Option.iter
    (fun test ->
      let c = parted ctx boolean test in
      let body_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (c, body_label, exit_label));
      Ir.place ctx.ir body_label ~depth:ctx.depth)
    test_first;
  ctx.loops <- { exit_label; continue_label = Some continue_label } :: ctx.loops;
  block ctx body;
  ctx.loops <- List.tl ctx.loops;
  place ctx continue_label;
  List.iter (statement ctx) update;
  (match test_after with
   | Some test -> Ir.terminate ctx.ir (Branch (parted ctx boolean test, top, exit_label))
   | None -> Ir.terminate ctx.ir (Jump top));
  ctx.depth <- ctx.depth - 1;
  Ir.place ctx.ir exit_label ~depth:ctx.depth

and switched ctx (s : Counted_tree.switched) =
  match s with
  | Integer_switch (d, cases) ->
      let r = Ir.integer_variable ctx.ir in
      Ir.move ctx.ir r (as_integer ctx (integer ctx d.run));
      switch_cases ctx d.then_dropped (fun test -> Ir.compare ctx.ir Equal r (as_source ctx (integer ctx test))) cases
  | Text_switch (d, cases) ->
      let r = Ir.reference_variable ctx.ir in
      Ir.reference_move ctx.ir r (text ctx d.run);
      switch_cases ctx d.then_dropped (fun test -> Ir.texts_equal ctx.ir r (text ctx test)) cases

and switch_cases : 'form. context -> Counted_tree.temporary list -> ('form Counted_tree.node -> Ir.boolean) -> 'form Counted_tree.case list -> unit =
 fun ctx dropped matched cases ->
  temporaries_dropped ctx dropped;
  let exit_label = Ir.new_label ctx.ir in
  let labels = Long_lists.map (fun _ -> Ir.new_label ctx.ir) cases in
  List.iter2
    (fun (case : 'form Counted_tree.case) case_label ->
      match case.test with
      | Some (Equal_to test) ->
          let c = matched test.run in
          temporaries_dropped ctx test.then_dropped;
          let next = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (c, case_label, next));
          Ir.place ctx.ir next ~depth:ctx.depth
      | Some (Never_equal_to test) ->
          discarded ctx test.run;
          temporaries_dropped ctx test.then_dropped
      | None -> ())
    cases labels;
  let default = List.fold_left2 (fun found (case : 'form Counted_tree.case) l -> match found, case.test with None, None -> Some l | _ -> found) None cases labels in
  Ir.terminate ctx.ir (Jump (match default with Some l -> l | None -> exit_label));
  ctx.loops <- { exit_label; continue_label = None } :: ctx.loops;
  List.iter2
    (fun (case : 'form Counted_tree.case) l ->
      place ctx l;
      block ctx case.body)
    cases labels;
  ctx.loops <- List.tl ctx.loops;
  place ctx exit_label

type program = { functions : (string * Ir.graph) list; entry : Ir.graph; words : string list }

(* debt q279: top_level_names, declared_callee and unknown_builtins_refused read the AST before the tree is built *)
let top_level_names (statements : statement list) : (int, string) Hashtbl.t =
  let names = Hashtbl.create 16 in
  List.iter
    (function
      | Declare (_, declarators) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern with Leaf (To_name (name, Local { binding; _ }, _)) -> Hashtbl.replace names (Binding.to_int binding) name | _ -> ())
            declarators
      | _ -> ())
    statements;
  names

let declared_callee (facts : Program_facts.t) (f : Counted_tree.func) : callee =
  let definition = (snd (Program_facts.Binding_table.find facts.functions f.binding)).definition in
  let parameters =
    Long_lists.map
      (fun (c, (p : parameter_name)) ->
        match class_of_class c with Some r -> r | None -> refuse "a parameter of a kind other than an integer, a boolean, a string, a number or an array of them" (Some p.position))
      (Long_lists.combine f.parameters definition.parameters.names)
  in
  let result =
    match f.result with
    | None -> None
    | Some c -> (
        match class_of_class c with
        | Some r -> Some r
        | None -> refuse "a function's result of a kind other than an integer, a boolean, a string, a number or an array of them" (Some definition.position))
  in
  { label = f.name; parameters; result }

let callees (facts : Program_facts.t) (tree : Counted_tree.program) : (int, callee) Hashtbl.t =
  let functions = Hashtbl.create 16 in
  List.iter (fun (body : Counted_tree.function_body) -> Hashtbl.replace functions body.signature.func (declared_callee facts body.signature)) tree.functions;
  functions

let math_methods = [ "min"; "max"; "floor"; "ceil"; "round"; "trunc"; "abs"; "imul"; "sqrt" ]

let global_functions = [ "String"; "Number"; "toNumber"; "toI32"; "toI64"; "divTrunc"; "divFloor"; "wrapI32" ]

let unknown_builtins_refused (statements : statement list) =
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee; _ }) when is_print_line callee -> ()
      | Tree_nodes.An_expression (Call { callee = Member { receiver = Name ("Math", (Global _ | Undeclared), _); key; position = at; _ }; _ })
        when not (List.mem key math_methods) ->
          refuse ("a call of Math." ^ key) (Some at)
      | Tree_nodes.An_expression (Call { callee = Member { receiver = Name (owner, (Global _ | Undeclared), _); key; position = at; _ }; _ })
        when owner <> "Math" ->
          refuse (owner ^ "." ^ key) (Some at)
      | Tree_nodes.An_expression (Call { callee = Name (name, (Global _ | Undeclared), at); _ }) when not (List.mem name global_functions) ->
          refuse ("a call of " ^ name) (Some at)
      | _ -> ())
    statements

let program ~(facts : Program_facts.t) ~(census : Trap_census.census) ~(inlining : Inlining.t) ~functions ~(statements : statement list) (tree : Counted_tree.program) : program =
  let carried = Constant_bindings.carried_table () in
  let globals = Hashtbl.create 16 and bodies = Hashtbl.create 16 in
  List.iter (fun (f : Counted_tree.function_body) -> Hashtbl.replace bodies f.signature.func f) tree.functions;
  let names = top_level_names statements in
  let named = Global_uses.named facts.global_uses in
  let words =
    List.filter_map
      (fun binding ->
        let key = Binding.to_int binding in
        (* debt q283: a constant needs no word; x86 finds its globals by binding until the tree lists them (column 0, commit 8) *)
        if Constant_bindings.top_constant facts.constant_bindings binding <> None then None
        else
          match class_of_kind (Program_facts.binding_kind facts binding) with
          | Some c ->
              let word = Printf.sprintf "%s.word%d" (Option.value ~default:"top" (Hashtbl.find_opt names key)) key in
              Hashtbl.replace globals key { word; class_of = c };
              Some word
          | None -> None)
      (List.sort (fun a b -> compare (Binding.to_int a) (Binding.to_int b)) named)
  in
  let context part ~standalone =
    {
      ir = Ir.create ();
      part;
      inlining;
      context = Inlining.standalone_context inlining standalone;
      copy_exit = None;
      functions;
      globals;
      facts;
      census;
      carried;
      locals = Hashtbl.create 32;
      loops = [];
      depth = 0;
      place = None;
      proved_items = Counted_tree.Key_table.create 8;
      bodies;
      temporaries = Hashtbl.create 16;
      holds = Hashtbl.create 16;
    }
  in
  let function_graph (body : Counted_tree.function_body) =
    let f = Hashtbl.find functions body.signature.func in
    let ctx = context (Function_body { result = f.result }) ~standalone:(Some body.signature.binding) in
    Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
    let parameters = Array.of_list body.parameters in
    List.iteri
      (fun i c ->
        let local = local_of_register (Ir.parameter ctx.ir c i) in
        Hashtbl.replace ctx.locals (Binding.to_int parameters.(i).Counted_tree.binding) local)
      f.parameters;
    List.iter
      (fun ((parameter : Counted_tree.local), h) ->
        match Hashtbl.find_opt ctx.locals (Binding.to_int parameter.binding) with
        | Some (Reference_local r) ->
            Ir.text_shared ctx.ir r;
            hold_kept ctx h r
        | _ -> ())
      body.held_parameters;
    block ctx body.body;
    if Ir.is_open ctx.ir then Ir.terminate ctx.ir (Return None);
    (f.label, Ir.finished ctx.ir)
  in
  let functions_graphs = Long_lists.map function_graph tree.functions in
  let ctx = context Entry ~standalone:None in
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
  List.iter (statement ctx) tree.entry.statements;
  Ir.terminate ctx.ir Exit;
  { functions = functions_graphs; entry = Ir.finished ctx.ir; words }
