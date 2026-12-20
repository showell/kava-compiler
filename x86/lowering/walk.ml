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

type known = Known_integer of int64 | Known_double of float | Known_boolean of bool | Known_text of string

type bound = Fresh | Aliased of Counted_tree.local | Constant of known

type held_value = Held_text of Ir.reference | Held_word of Ir.integer

type context = {
  ir : Ir.t;
  part : part;
  inlining : Inline_decisions.t;
  mutable context : Inline_decisions.context;
  mutable copy_exit : (Ir.label * Ir.register option) option;
  functions : (int, callee) Hashtbl.t;
  globals : (int, global) Hashtbl.t;
  census : Trap_census.census;
  carried : (int, known) Hashtbl.t;
  locals : (int, local) Hashtbl.t;
  mutable loops : loop list;
  mutable depth : int;
  mutable place : Lexer.source_position option;
  mutable fast_copy : (int * (int, Ir.integer) Hashtbl.t) option;
  bodies : (int, Counted_tree.function_body) Hashtbl.t;
  temporaries : (int, Ir.reference) Hashtbl.t;
  holds : (int, held_value) Hashtbl.t;
}

let is_safe (trapped : Counted_tree.trapped option) : bool = match trapped with None | Some { check = Proved_safe; _ } -> true | Some _ -> false

let rec is_light_integer (e : Counted_tree.integer) : bool =
  match e.form with
  | Integer_constant _ | Integer_common (Read _) -> true
  | Negated { value; trapped } -> is_light_integer value && is_safe trapped
  | Arithmetic { operator = Add | Subtract | Multiply; left; right; trapped } -> is_light_integer left && is_light_integer right && is_safe trapped
  | _ -> false

let rec is_light_number (e : Counted_tree.number) : bool =
  match e.form with
  | Number_constant _ | Number_common (Read _) -> true
  | Widened i -> is_light_integer i
  | Number_negated x -> is_light_number x
  | Number_arithmetic ((Add | Subtract | Multiply), l, r) -> is_light_number l && is_light_number r
  | _ -> false

let rec is_light_boolean (e : Counted_tree.boolean) : bool =
  match e.form with
  | Boolean_constant _ | Boolean_common (Read _) -> true
  | Integer_truth i -> is_light_integer i
  | Number_truth n -> is_light_number n
  | Not b -> is_light_boolean b && (match b.form with Number_truth _ | Text_truth _ -> false | _ -> true)
  | Compared (Integers_compared (_, l, r)) -> is_light_integer l && is_light_integer r
  | Compared (Numbers_compared (_, l, r)) -> is_light_number l && is_light_number r
  | Compared (Booleans_equal { left; right; _ }) -> is_light_boolean left && is_light_boolean right
  | _ -> false

let kava_bug what = failwith ("x86 bug: " ^ what)

let rec literal_constant (v : Counted_tree.value) : known =
  match v with
  | Integer { form = Integer_constant n; _ } -> Known_integer n
  | Number { form = Number_constant v; _ } -> Known_double v
  | Number { form = Widened { form = Integer_constant n; _ }; _ } -> Known_integer n
  | Boolean { form = Boolean_constant b; _ } -> Known_boolean b
  | Text { form = Constant_text s; _ } -> Known_text s
  | Text { form = Counted (_, t); _ } -> literal_constant (Text t)
  | _ -> kava_bug "a literal argument the band built as no constant"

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

let class_of_held (h : Counted_tree.held) : Ir.register_class option = match h with Static c -> class_of_class c | Dynamic -> Some Integer_class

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

let overflow_message (message : Trap_texts.messages) =
  match message with Trap_texts.Overflow_message s -> s | _ -> kava_bug "an overflow trap with no overflow message"

let zero_message (message : Trap_texts.messages) =
  match message with
  | Trap_texts.Remainder_messages { zero } -> zero
  | _ -> kava_bug "a remainder trap with no remainder message"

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

let integer_operation ?into ctx (operator : binary_operator) a b position (trapped : Counted_tree.trapped option) : whole =
  match bitwise_operation operator with
  | Some op -> Int (Ir.bitwise ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None -> (
      match trapped with
      | None -> plain ?into ctx operator a b position
      | Some { trap; check = Proved_safe; _ } ->
          Trap_census.recorded ctx.census trap Trap_census.Elided;
          plain ?into ctx operator a b position
      | Some { trap; message; _ } -> (
          let integer_type = Trap_census.trap_integer_type trap in
          match operator, integer_type with
          | (Add | Subtract), _ | Multiply, I32 ->
              let d = Ir.arithmetic ?into ctx.ir (Option.get (arithmetic_operation operator)) (as_integer ctx a) (as_source ctx b) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message message) (Outside (d, integer_type));
              Int d
          | Multiply, I64 -> Int (Ir.checked_product ?into ctx.ir ctx.census trap ~message:(overflow_message message) (as_integer ctx a) (as_source ctx b))
          | Remainder, _ ->
              let divisor = as_integer ctx b in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(zero_message message) (Zero divisor);
              Int (Ir.remainder ?into ctx.ir (as_integer ctx a) divisor)
          | _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)))

let local_value ctx local_id position : value =
  match Hashtbl.find_opt ctx.carried (local_id) with
  | Some (Known_boolean b) -> Value (Booleans, Ir.boolean_constant ctx.ir b)
  | Some (Known_text s) -> Value (References, Ir.text_constant ctx.ir s)
  | Some (Known_integer n) -> Value (Integers, Known n)
  | Some (Known_double v) -> Value (Doubles, Ir.double_constant ctx.ir v)
  | None -> (
      match Hashtbl.find_opt ctx.locals (local_id), Hashtbl.find_opt ctx.globals (local_id) with
      | Some (Integer_local r), _ -> Value (Integers, Int r)
      | Some (Boolean_local r), _ -> Value (Booleans, r)
      | Some (Reference_local r), _ -> Value (References, r)
      | Some (Double_local r), _ -> Value (Doubles, r)
      | None, Some g -> of_register (Ir.global_load ctx.ir g.class_of g.word)
      | None, None -> refuse "a binding of a kind other than an integer or a boolean" (Some position))

let read ctx l local_id position = of_value l (local_value ctx local_id position)

let integer_variable ctx local_id : Ir.integer option =
  match Hashtbl.find_opt ctx.locals (local_id) with Some (Integer_local r) -> Some r | _ -> None

let own_copy ctx r =
  let k = Ir.reference_variable ctx.ir in
  Ir.reference_move ctx.ir k r;
  k

let temporary_kept ctx (Counted_tree.Temporary t) r = Hashtbl.replace ctx.temporaries t r

let hold_kept ctx (Counted_tree.Hold h) r = Hashtbl.replace ctx.holds h (Held_text r)

let hold_word_kept ctx (Counted_tree.Hold h) w = Hashtbl.replace ctx.holds h (Held_word w)

let word_counted ctx name (w : Ir.integer) = ignore (Ir.call ctx.ir name [ Integer_register w ] ~result:(Some Integer_class))

let word_shared ctx w = word_counted ctx Dynamic_runtime.shared_name w

let word_dropped ctx w = word_counted ctx Dynamic_runtime.dropped_name w

let held_dropped ctx (held : held_value) = match held with Held_text r -> Ir.text_dropped ctx.ir r | Held_word w -> word_dropped ctx w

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
  List.iter (fun (Counted_tree.Hold h) -> Option.iter (held_dropped ctx) (Hashtbl.find_opt ctx.holds h)) holds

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

let stored ?(old_dropped = false) ctx l local_id v position =
  let v = Value (l, v) in
  match Hashtbl.find_opt ctx.locals (local_id) with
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
      match Hashtbl.find_opt ctx.globals (local_id) with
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
  | Dynamic e -> Value (Integers, Int (dynamic ctx e))

and dynamic_called ctx name (arguments : Ir.register list) (c : Ir.register_class) : Ir.register =
  match Ir.call ctx.ir name arguments ~result:(Some c) with Some r -> r | None -> kava_bug (name ^ " with no result")

and narrowed_word ctx (n : Counted_tree.narrowed) (is_tagged : Ir.t -> Ir.integer -> Ir.boolean) : Ir.integer =
  let w = dynamic ctx n.value in
  let message = match n.trapped.message with Trap_texts.Narrowed_message m -> m | _ -> kava_bug "a narrowing with no narrowing message" in
  Ir.trap_branch ctx.ir ctx.census n.trapped.trap ~message (Zero (Ir.integer_of_boolean ctx.ir (is_tagged ctx.ir w)));
  w

and dynamic_number ctx (w : Ir.integer) : Ir.double =
  match dynamic_called ctx Dynamic_runtime.number_name [ Integer_register w ] Double_class with Double_register d -> d | _ -> kava_bug "rt.dyn_number's class"

and dynamic_truth ctx (w : Ir.integer) : Ir.boolean =
  match dynamic_called ctx Dynamic_runtime.truth_name [ Integer_register w ] Boolean_class with Boolean_register b -> b | _ -> kava_bug "rt.dyn_truth's class"

and dynamic_text ctx (w : Ir.integer) : Ir.reference =
  match dynamic_called ctx Dynamic_runtime.text_name [ Integer_register w ] Reference_class with Reference_register r -> r | _ -> kava_bug "rt.dyn_text's class"

and boxed ctx (v : Counted_tree.value) : Ir.integer =
  match v with
  | Integer e -> Ir.double_bits ctx.ir (widened ctx (integer ctx e))
  | Number e -> Dynamic_runtime.box_number ctx.ir (number ctx e)
  | Boolean e -> Dynamic_runtime.box_boolean ctx.ir (boolean ctx e)
  | Text e ->
      let r = text ctx e in
      (match e.form with Counted ({ kept = Given_to_its_place; _ }, _) -> () | _ -> Ir.text_shared ctx.ir r);
      Dynamic_runtime.box_text ctx.ir r
  | Dynamic e -> dynamic ctx e
  | Array _ -> refuse "an array as a dynamic value (column 3)" ctx.place
  | Effect _ -> refuse "a value of a function with no result" ctx.place

and dynamic ctx (d : Counted_tree.dynamic) : Ir.integer =
  placed ctx d;
  let ir = ctx.ir in
  let int32 w =
    match Ir.call ir Wrap_i32.name [ Double_register (dynamic_number ctx w) ] ~result:(Some Integer_class) with
    | Some (Integer_register r) -> r
    | _ -> kava_bug "rt.wrap_i32 with no integer"
  in
  let as_number (i : Ir.integer) = Ir.double_bits ir (Ir.double_of_integer ir i) in
  let operated (operator : binary_operator) a b =
    match bitwise_operation operator with
    | Some op ->
        let x = int32 a in
        as_number (Ir.bitwise ir op x (Register (int32 b)))
    | None ->
    let name =
      match operator with
      | Add -> Dynamic_runtime.add_name
      | Subtract -> Dynamic_runtime.arithmetic_name Double_subtract
      | Multiply -> Dynamic_runtime.arithmetic_name Double_multiply
      | Divide -> Dynamic_runtime.arithmetic_name Double_divide
      | Remainder -> Dynamic_runtime.remainder_name
      | _ -> refuse "a dynamic operator other than + - * / % and the bitwise ones (a power of numbers is math_pow)" (Some (node_place d))
    in
    match dynamic_called ctx name [ Integer_register a; Integer_register b ] Integer_class with Integer_register w -> w | _ -> kava_bug (name ^ "'s class")
  in
  match d.form with
  | Boxed v -> boxed ctx v
  | Dynamic_common (Read { local = local_id; _ }) ->
      let w = as_integer ctx (read ctx Integers local_id (node_place d)) in
      word_shared ctx w;
      w
  | Dynamic_common (Write { place = { local = local_id; _ }; value }) ->
      let w = dynamic ctx value in
      replaced ctx local_id w (node_place d);
      word_shared ctx w;
      w
  | Dynamic_common c -> as_integer ctx (common ctx d Integers (fun ctx x -> Int (dynamic ctx x)) c)
  | Undefined_value -> Ir.constant ir Dynamic_runtime.undefined_word
  | Null_value -> Ir.constant ir Dynamic_runtime.null_word
  | Dynamic_unary (Negate, x) -> Dynamic_runtime.box_number ir (Ir.double_negated ir (consumed_number ctx x))
  | Dynamic_unary (Plus, x) -> Dynamic_runtime.box_number ir (consumed_number ctx x)
  | Dynamic_unary (Bit_not, x) ->
      let w = dynamic ctx x in
      let n = int32 w in
      word_dropped ctx w;
      as_number (Ir.bit_not ir n)
  | Dynamic_unary _ -> kava_bug "a dynamic unary operator the band builds no form for"
  | Dynamic_binary (operator, left, right) ->
      let a = as_integer ctx (kept ctx Integers (Int (dynamic ctx left)) ~later:(Counted_tree.writes right)) in
      let b = dynamic ctx right in
      let w = operated operator a b in
      word_dropped ctx a;
      word_dropped ctx b;
      w
  | Dynamic_logical { operator; left; right } ->
      let a = dynamic ctx left in
      let result = Ir.integer_variable ir in
      Ir.move ir result a;
      let evaluated = Ir.new_label ir and after = Ir.new_label ir in
      (match operator with
       | And -> Ir.terminate ir (Branch (dynamic_truth ctx a, evaluated, after))
       | Or -> Ir.terminate ir (Branch (dynamic_truth ctx a, after, evaluated))
       | Nullish ->
           let equals word = Ir.compare ir Equal a (Register (Ir.constant ir word)) in
           let nullish = Ir.boolean_or ir (equals Dynamic_runtime.undefined_word) (equals Dynamic_runtime.null_word) in
           Ir.terminate ir (Branch (nullish, evaluated, after)));
      Ir.place ir evaluated ~depth:ctx.depth;
      word_dropped ctx a;
      Ir.move ir result (parted ctx dynamic right);
      place ctx after;
      result
  | Dynamic_compound { place = { local = local_id; _ }; operator; value } ->
      let current = as_integer ctx (kept ctx Integers (read ctx Integers local_id (node_place d)) ~later:(Counted_tree.writes value)) in
      word_shared ctx current;
      let v = dynamic ctx value in
      let w = operated operator current v in
      word_dropped ctx current;
      word_dropped ctx v;
      replaced ctx local_id w (node_place d);
      word_shared ctx w;
      w
  | Dynamic_step { place = { local = local_id; _ }; step; fixity } -> (
      let n = dynamic_number ctx (as_integer ctx (read ctx Integers local_id (node_place d))) in
      let op : Ir.double_arithmetic = match step with Increment -> Double_add | Decrement -> Double_subtract in
      let stepped = Dynamic_runtime.box_number ir (Ir.double_arithmetic ir op n (Ir.double_constant ir 1.0)) in
      replaced ctx local_id stepped (node_place d);
      match fixity with Postfix -> Dynamic_runtime.box_number ir n | Prefix -> stepped)

and discarded ctx (v : Counted_tree.value) =
  match v with Effect e -> effect_call ctx e | Dynamic e -> word_dropped ctx (dynamic ctx e) | v -> ignore (value ctx v)

and replaced ctx local_id (w : Ir.integer) position =
  let old = Ir.integer_variable ctx.ir in
  Ir.move ctx.ir old (as_integer ctx (read ctx Integers local_id position));
  stored ctx Integers local_id (Int w) position;
  word_dropped ctx old

and consumed_number ctx (x : Counted_tree.dynamic) : Ir.double =
  let w = dynamic ctx x in
  let n = dynamic_number ctx w in
  word_dropped ctx w;
  n

and effect_call ctx (e : Counted_tree.effect) =
  placed ctx e;
  match e.form with Effect_call { site; arguments; passing } -> ignore (call ctx e site arguments passing)

and common : 'form 'r. context -> 'form Counted_tree.node -> 'r lowering -> (context -> 'form Counted_tree.node -> 'r) -> 'form Counted_tree.common -> 'r =
 fun ctx e l lower c ->
  match c with
  | Read { local = local_id; _ } -> read ctx l local_id (node_place e)
  | Write { place = { local = local_id; _ }; value } ->
      let v = lower ctx value in
      stored ctx l local_id v (node_place e);
      v
  | Call { site; arguments; passing } -> (
      match call ctx e site arguments passing with Some r -> of_value l (of_register r) | None -> kava_bug "a call with no result read as a value")
  | Item { array = a; index; proved = Some access; _ } when fast_items ctx access <> None ->
      let layout, c = array_layout a in
      let i = as_integer ctx (integer ctx index) in
      of_value l (of_register (Ir.item_load ctx.ir c (Option.get (fast_items ctx access)) i layout))
  | Item { array = a; index; trapped } ->
      let layout, c = array_layout a in
      let r = kept ctx References (array ctx a) ~later:(Counted_tree.writes index) in
      let i = as_integer ctx (integer ctx index) in
      item_checked ctx trapped ~stored:false r i;
      of_value l (of_register (Ir.item_load ctx.ir c (Ir.items_address ctx.ir r) i layout))
  | Store_item { array = a; index; value; old; proved = Some access; _ } when fast_items ctx access <> None ->
      let layout, c = array_layout a in
      let i = as_integer ctx (kept ctx Integers (integer ctx index) ~later:(Counted_tree.writes value)) in
      let r = value_register ctx c (Value (l, lower ctx value)) in
      item_stored ctx ~is_text:(old = Old_dropped) (Option.get (fast_items ctx access)) i r layout;
      of_value l (of_register r)
  | Store_item { array = a; index; value; old; trapped } ->
      let layout, c = array_layout a in
      let items = kept ctx References (array ctx a) ~later:(Counted_tree.writes index || Counted_tree.writes value) in
      let i = as_integer ctx (kept ctx Integers (integer ctx index) ~later:(Counted_tree.writes value)) in
      let r = value_register ctx c (Value (l, lower ctx value)) in
      item_checked ctx trapped ~stored:true items i;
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
  | Conditional { test; arms } -> conditional ctx l lower test arms

and call : 'form. context -> 'form Counted_tree.node -> Counted_tree.call_site -> Counted_tree.value list -> Counted_tree.passing list -> Ir.register option =
 fun ctx e site arguments passing ->
  let callee = site.callee in
  match Hashtbl.find_opt ctx.functions callee.func with
  | None -> kava_bug "a call of a function with no callee"
  | Some f -> (
      if List.length arguments <> List.length f.parameters then refuse "a call with other than one argument for each parameter" (Some (node_place e));
      match Inline_decisions.copied ctx.inlining ctx.context site with
      | Some context -> inlined ctx f callee context (Long_lists.map (bound_as ctx) (Long_lists.combine (Long_lists.combine arguments passing) callee.parameters)) arguments
      | None -> called ctx f arguments)

and bound_as ctx (((argument : Counted_tree.value), (passing : Counted_tree.passing)), (parameter : Counted_tree.parameter)) : bound =
  if parameter.written || parameter.parameter_class = Dynamic then Fresh
  else
    match passing with
    | Literal_argument -> Constant (literal_constant argument)
    | Local_argument { local; aliasable } -> (
        match Hashtbl.find_opt ctx.carried (local.local) with
        | Some k -> Constant k
        | None -> if aliasable && not (Hashtbl.mem ctx.globals (local.local)) then Aliased local else Fresh)
    | Evaluated_argument -> Fresh

and integer ctx (e : Counted_tree.integer) : whole =
  placed ctx e;
  match e.form with
  | Integer_constant n -> Known n
  | Integer_common (Conditional { test; arms = Selectable (yes, no) }) when is_light_integer yes && is_light_integer no -> (
      match yes.form, no.form with
      | Integer_constant 1L, Integer_constant 0L -> Int (Ir.integer_of_boolean ctx.ir (tested ctx test ~negated:false))
      | Integer_constant 0L, Integer_constant 1L -> Int (Ir.integer_of_boolean ctx.ir (tested ctx test ~negated:true))
      | _ ->
          let t = boolean ctx test in
          let y = as_integer ctx (integer ctx yes) in
          let n = as_integer ctx (integer ctx no) in
          Int (Ir.integer_select ctx.ir t ~yes:y ~no:n))
  | Integer_common c -> common ctx e Integers integer c
  | Negated { value = operand; trapped } -> (
      let x = integer ctx operand in
      match trapped with
      | Some { trap; check = Written; message } ->
          let d = Ir.negated ctx.ir (as_integer ctx x) in
          Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message message) (Outside (d, Trap_census.trap_integer_type trap));
          Int d
      | Some { trap; _ } -> Trap_census.recorded ctx.census trap Trap_census.Elided; Int (Ir.negated ctx.ir (as_integer ctx x))
      | None -> Int (Ir.negated ctx.ir (as_integer ctx x)))
  | Bit_not operand -> Int (Ir.bit_not ctx.ir (as_integer ctx (integer ctx operand)))
  | Arithmetic { operator; left; right; trapped } ->
      let a = kept ctx Integers (integer ctx left) ~later:(Counted_tree.writes right) in
      let b = integer ctx right in
      integer_operation ctx operator a b (node_place e) trapped
  | Integer_compound { place = { local = local_id; _ }; operator; value; trapped } ->
      let current = kept ctx Integers (read ctx Integers local_id (node_place e)) ~later:(Counted_tree.writes value) in
      let v = integer ctx value in
      let result = integer_operation ?into:(integer_variable ctx local_id) ctx operator current v (node_place e) trapped in
      stored ctx Integers local_id result (node_place e);
      result
  | Integer_step { place = { local = local_id; _ }; step; fixity; trapped } ->
      let current = read ctx Integers local_id (node_place e) in
      let before = match fixity with Postfix -> Some (copied ctx Integers current) | Prefix -> None in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let after = integer_operation ?into:(integer_variable ctx local_id) ctx operator current (Known 1L) (node_place e) trapped in
      stored ctx Integers local_id after (node_place e);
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
  | Divided { floored; left; right; trapped; _ } -> divided ctx ~floored left right trapped
  | Wrapped { value = a; trapped; _ } ->
      (match trapped with
       | Some { trap; _ } -> Trap_census.recorded ctx.census trap Trap_census.Kept
       | None -> kava_bug "a wrapI32 with no trap proved");
      Int (Ir.low_word ctx.ir (as_integer ctx (integer ctx a)))
  | Number_wrapped { value = a; trapped; _ } -> (
      (match trapped with
       | Some { trap; _ } -> Trap_census.recorded ctx.census trap Trap_census.Kept
       | None -> kava_bug "a wrapI32 with no trap proved");
      match Ir.call ctx.ir Wrap_i32.name [ Double_register (number ctx a) ] ~result:(Some Integer_class) with
      | Some (Integer_register r) -> Int r
      | _ -> kava_bug "rt.wrap_i32 with no integer")
  | Converted { width; source; at; trapped } -> (
      let messages (message : Trap_texts.messages) =
        match message with
        | Trap_texts.Conversion_message { before; after } -> (before, after)
        | _ -> kava_bug "a conversion trap with no conversion message"
      in
      let unconverted () =
        match source with
        | Integer_source a -> integer ctx a
        | Number_source _ -> refuse "a number (f64) operation" (Some at)
      in
      match trapped, source with
      | None, _ -> unconverted ()
      | Some { trap; check = Kept; _ }, _ ->
          Trap_census.kept ctx.census trap;
          unconverted ()
      | Some { trap; message; _ }, Integer_source a ->
          let v = as_integer ctx (integer ctx a) in
          let before, after = messages message in
          Ir.converted_branch ctx.ir ctx.census trap ~before ~after v width;
          Int v
      | Some { trap; message; _ }, Number_source a ->
          let v = number ctx a in
          let before, after = messages message in
          Int (Ir.converted_number ctx.ir ctx.census trap ~before ~after v width))
  | Integer_math { name; arguments; trapped } -> math ctx name arguments trapped (node_place e)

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
  | Number_compound { place = { local = local_id; _ }; operator; value } ->
      let current = kept ctx Doubles (read ctx Doubles local_id (node_place e)) ~later:(Counted_tree.writes value) in
      let v = number ctx value in
      let result = match operator with Remainder -> Ir.double_remainder ctx.ir current v | _ -> Ir.double_arithmetic ctx.ir (double_operation operator) current v in
      stored ctx Doubles local_id result (node_place e);
      result
  | Number_step { place = { local = local_id; _ }; step; fixity } ->
      let current = read ctx Doubles local_id (node_place e) in
      let before = match fixity with Postfix -> Some (copied ctx Doubles current) | Prefix -> None in
      let op : Ir.double_arithmetic = match step with Increment -> Double_add | Decrement -> Double_subtract in
      let after = Ir.double_arithmetic ctx.ir op current (Ir.double_constant ctx.ir 1.0) in
      stored ctx Doubles local_id after (node_place e);
      (match before with Some b -> b | None -> after)
  | To_number { value = a; trapped; _ } ->
      (match trapped with
       | Some { trap; _ } -> Trap_census.kept ctx.census trap
       | None -> ());
      number ctx a
  | Number_math { name; arguments } -> math_number ctx name arguments (node_place e)
  | Text_read s -> Text_number.read ctx.ir (text ctx s)
  | Number_of_dynamic d -> consumed_number ctx d
  | Number_narrowed n -> Ir.double_of_bits ctx.ir (narrowed_word ctx n Dynamic_runtime.tagged_number)

and double_operation (operator : binary_operator) : Ir.double_arithmetic =
  match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide

and boolean ctx (e : Counted_tree.boolean) : Ir.boolean =
  placed ctx e;
  match e.form with
  | Boolean_constant b -> Ir.boolean_constant ctx.ir b
  | Boolean_common (Conditional { test; arms = Selectable (yes, no) }) when is_light_boolean yes && is_light_boolean no -> (
      match yes.form, no.form with
      | Boolean_constant true, Boolean_constant false -> tested ctx test ~negated:false
      | Boolean_constant false, Boolean_constant true -> tested ctx test ~negated:true
      | _ ->
          let t = boolean ctx test in
          let y = boolean ctx yes in
          Ir.boolean_select ctx.ir t ~yes:y ~no:(boolean ctx no))
  | Boolean_common c -> common ctx e Booleans boolean c
  | Not operand -> Ir.boolean_not ctx.ir (boolean ctx operand)
  | Integer_truth x -> Ir.compare ctx.ir Unequal (as_integer ctx (integer ctx x)) (Immediate 0l)
  | Number_truth x -> Ir.double_truth ctx.ir (number ctx x)
  | Text_truth x -> Ir.compare ctx.ir Unequal (Ir.text_length ctx.ir (text ctx x)) (Immediate 0l)
  | Compared c -> compared ctx c
  | Logical { operator; left; right } -> logical ctx operator left right
  | Dynamic_truth d ->
      let w = dynamic ctx d in
      let b = dynamic_truth ctx w in
      word_dropped ctx w;
      b
  | Boolean_narrowed n -> Ir.compare ctx.ir Unequal (Ir.word_bitwise ctx.ir Word_and (narrowed_word ctx n Dynamic_runtime.tagged_boolean) (Immediate 1l)) (Immediate 0l)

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
  | Dynamics_compared (operator, left, right) -> (
      let a = as_integer ctx (kept ctx Integers (Int (dynamic ctx left)) ~later:(Counted_tree.writes right)) in
      let b = dynamic ctx right in
      let asked name x y =
        match dynamic_called ctx name [ Integer_register x; Integer_register y ] Boolean_class with
        | Boolean_register r -> r
        | _ -> kava_bug (name ^ "'s class")
      in
      let answer =
        match operator with
        | Strict_equal -> asked Dynamic_runtime.equal_name a b
        | Strict_not_equal -> Ir.boolean_not ctx.ir (asked Dynamic_runtime.equal_name a b)
        | Less -> asked Dynamic_runtime.less_name a b
        | Greater -> asked Dynamic_runtime.less_name b a
        | Less_or_equal -> asked Dynamic_runtime.less_or_equal_name a b
        | Greater_or_equal -> asked Dynamic_runtime.less_or_equal_name b a
        | _ -> kava_bug "a dynamic comparison of no comparing operator"
      in
      word_dropped ctx a;
      word_dropped ctx b;
      answer)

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
  | Text_narrowed n ->
      Dynamic_runtime.payload_text ctx.ir (narrowed_word ctx n Dynamic_runtime.tagged_string)
  | Type_text d -> (
      let w = dynamic ctx d in
      match dynamic_called ctx Dynamic_runtime.type_of_name [ Integer_register w ] Reference_class with
      | Reference_register r ->
          word_dropped ctx w;
          r
      | _ -> kava_bug "rt.dyn_type_of's class")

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
  | Made (Of_dynamic x) ->
      let w = as_integer ctx (kept ctx Integers (Int (dynamic ctx x)) ~later) in
      let r = dynamic_text ctx w in
      word_dropped ctx w;
      (r, true)

and called ctx (f : callee) (arguments : Counted_tree.value list) : Ir.register option =
  let values = evaluated_in_order ctx arguments in
  let registers = Long_lists.map (fun (c, v) -> value_register ctx c v) (Long_lists.combine f.parameters values) in
  Ir.call ctx.ir f.label registers ~result:f.result
and inlined ctx (f : callee) (target : Counted_tree.func) (copy_context : Inline_decisions.context) (plan : bound list) (arguments : Counted_tree.value list) : Ir.register option =
  let body : Counted_tree.function_body =
    match Hashtbl.find_opt ctx.bodies target.func with Some b -> b | None -> kava_bug "an inlined function with no body in the counted tree"
  in
  let rec evaluated acc = function
    | [] -> List.rev acc
    | (((argument : Counted_tree.value), (p : bound)), later) :: rest -> (
        match p with
        | Fresh ->
            let v = value ctx argument in
            evaluated ((p, Some (if later then copied_value ctx v else v)) :: acc) rest
        | Aliased _ | Constant _ -> evaluated ((p, None) :: acc) rest)
  in
  let values = evaluated [] (Long_lists.combine (Long_lists.combine arguments plan) (writes_later arguments)) in
  let classes = Array.of_list f.parameters and parameters = Array.of_list body.parameters in
  let carried_before = ref [] in
  let fresh_parameters = Hashtbl.create 8 in
  let bind i ((p : bound), (value : value option)) =
    let parameter = parameters.(i) and c = classes.(i) in
    match p, value with
    | Aliased caller, _ -> (
        match Hashtbl.find_opt ctx.locals (caller.local) with
        | Some local -> Hashtbl.replace ctx.locals (parameter.local) local
        | None -> kava_bug "an aliased argument that is no local")
    | Constant k, _ ->
        let k = match c, k with Integer_class, Known_double v -> Known_integer (Int64.of_float v) | Double_class, Known_integer n -> Known_double (Int64.to_float n) | _ -> k in
        carried_before := (parameter.local, Hashtbl.find_opt ctx.carried (parameter.local)) :: !carried_before;
        Hashtbl.replace ctx.carried (parameter.local) k
    | Fresh, Some v ->
        Hashtbl.replace fresh_parameters (parameter.local) ();
        let r = register_variable ctx c in
        moved_into ctx r v;
        Hashtbl.replace ctx.locals (parameter.local) (local_of_register r)
    | Fresh, None -> kava_bug "a Fresh argument with no value"
  in
  List.iteri bind values;
  List.iter
    (fun ((parameter : Counted_tree.local), h) ->
      match Hashtbl.find_opt ctx.locals (parameter.local) with
      | Some (Reference_local r) when Hashtbl.mem fresh_parameters (parameter.local) ->
          Ir.text_shared ctx.ir r;
          hold_kept ctx h r
      | Some (Integer_local w) when parameter.cls = Some Dynamic -> hold_word_kept ctx h w
      | _ -> ())
    body.held_parameters;
  let result : Ir.register option = Option.map (register_variable ctx) f.result in
  let exit_label = Ir.new_label ctx.ir in
  let outer_context = ctx.context and outer_exit = ctx.copy_exit in
  ctx.context <- copy_context;
  ctx.copy_exit <- Some (exit_label, result);
  Trap_census.copy_entered ctx.census;
  block ctx body.body;
  Trap_census.copy_left ctx.census;
  ctx.context <- outer_context;
  ctx.copy_exit <- outer_exit;
  place ctx exit_label;
  List.iter (fun (b, before) -> match before with Some k -> Hashtbl.replace ctx.carried (b) k | None -> Hashtbl.remove ctx.carried (b)) !carried_before;
  result

and divided ctx ~floored (a : Counted_tree.integer) (b : Counted_tree.integer) ({ trap; check; message } : Counted_tree.trapped) : whole =
  let a = as_integer ctx (kept ctx Integers (integer ctx a) ~later:(Counted_tree.writes b)) in
  let b = as_integer ctx (integer ctx b) in
  match check with
  | Proved_safe ->
      Trap_census.recorded ctx.census trap Trap_census.Elided;
      Int (Ir.quotient ctx.ir ~floored a b)
  | Written | Kept -> kava_bug "a division's check with no divisor tests"
  | Divisor_tested tests ->
      let overflow, zero =
        match message with
        | Trap_texts.Division_messages { overflow; zero } -> (overflow, zero)
        | _ -> kava_bug "a division trap with no division messages"
      in
      let zero = if tests.zero_tested then Some zero else None and overflow = if tests.overflow_tested then Some overflow else None in
      Int (Ir.checked_quotient ctx.ir ctx.census trap ~floored ~zero ~overflow a b)

and evaluated_in_order ctx (arguments : Counted_tree.value list) : value list =
  Long_lists.map (fun (a, later) -> let v = value ctx a in if later then copied_value ctx v else v) (Long_lists.combine arguments (writes_later arguments))

and math ctx key (arguments : Counted_tree.integer list) (trapped : Counted_tree.trapped option) position : whole =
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
      match trapped with
      | Some { trap; message; _ } ->
          Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message message) (Outside (d, Trap_census.trap_integer_type trap));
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
  | "fround", [ a ] -> Ir.double_single ir a
  | "abs", [ a ] -> magnitude a
  | "trunc", [ a ] -> truncated a
  | "floor", [ a ] -> floored a
  | "ceil", [ a ] -> ceiled a
  | "round", [ a ] -> rounded a
  | ("min" | "max"), first :: rest -> List.fold_left picked first rest
  | _ -> refuse ("a call of Math." ^ key ^ " on numbers") (Some position)

and item_checked ctx (trapped : Counted_tree.trapped option) ~stored a i =
  match trapped with
  | None -> kava_bug "an item's read or store with no trap proved"
  | Some { trap; message; _ } ->
      let message = match message with Trap_texts.Outside_message s -> s | _ -> kava_bug "an item trap with no outside message" in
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

and logical ctx operator (left : Counted_tree.boolean) (right : Counted_tree.boolean Counted_tree.part) : Ir.boolean =
  if is_light_boolean right.run then begin
    let l = kept ctx Booleans (boolean ctx left) ~later:(Counted_tree.writes right.run) in
    let r = parted ctx boolean right in
    if operator = And then Ir.boolean_and ctx.ir l r else Ir.boolean_or ctx.ir l r
  end
  else
      let result = Ir.boolean_variable ctx.ir in
      let l = boolean ctx left in
      Ir.boolean_move ctx.ir result l;
      let right_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (if operator = And then Branch (l, right_label, done_label) else Branch (l, done_label, right_label));
      Ir.place ctx.ir right_label ~depth:ctx.depth;
      Ir.boolean_move ctx.ir result (parted ctx boolean right);
      place ctx done_label;
      result

and conditional : type form r. context -> r lowering -> (context -> form Counted_tree.node -> r) -> Counted_tree.boolean -> form Counted_tree.arms -> r =
 fun ctx l lower test arms ->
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
  match arms with
  | Branched (yes, no) -> branched yes no
  | Selectable (yes, no) -> branched { run = yes; then_dropped = [] } { run = no; then_dropped = [] }

and tested ctx test ~negated =
  let t = boolean ctx test in
  if negated then Ir.boolean_not ctx.ir t else t

and declared ctx (declared_local : Counted_tree.local) (initial : Counted_tree.value Counted_tree.part) (held : Counted_tree.hold option) position =
  let local_id = declared_local.local in
      match Option.bind declared_local.cls class_of_held with
      | Some _ when Hashtbl.mem ctx.globals (local_id) -> (
          match part_value ctx initial with Value (l, v) -> stored ctx l local_id v position)
      | Some Integer_class ->
          let v = of_value Integers (part_value ctx initial) in
          let r = Ir.integer_variable ctx.ir in
          Hashtbl.replace ctx.locals (local_id) (Integer_local r);
          stored ctx Integers local_id v position;
          Option.iter (fun h -> hold_word_kept ctx h r) held
      | Some Boolean_class ->
          let v = part_value ctx initial in
          let r = Ir.boolean_variable ctx.ir in
          Ir.boolean_move ctx.ir r (of_value Booleans v);
          Hashtbl.replace ctx.locals (local_id) (Boolean_local r)
      | Some Reference_class ->
          let v = value ctx initial.run in
          let r = Ir.reference_variable ctx.ir in
          Ir.reference_move ctx.ir r (of_value References v);
          Hashtbl.replace ctx.locals (local_id) (Reference_local r);
          Option.iter (fun h -> hold_kept ctx h r) held;
          temporaries_dropped ctx initial.then_dropped
      | Some Double_class ->
          let v = part_value ctx initial in
          let r = Ir.double_variable ctx.ir in
          Ir.double_move ctx.ir r (of_value Doubles v);
          Hashtbl.replace ctx.locals (local_id) (Double_local r)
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
  | Print_dynamic p ->
      let w = dynamic ctx p.run in
      let r =
        match dynamic_called ctx Dynamic_runtime.printed_name [ Integer_register w ] Reference_class with
        | Reference_register r -> r
        | _ -> kava_bug "rt.dyn_printed's class"
      in
      Ir.print_line ctx.ir r;
      Ir.text_dropped ctx.ir r;
      word_dropped ctx w;
      temporaries_dropped ctx p.then_dropped
  | Run p -> effect ctx p
  | Declare { local; value; held; position } -> declared ctx local value held position
  | Text_write { place = { local = local_id; _ }; value; old; position } -> stored ~old_dropped:(old = Old_dropped) ctx References local_id (parted ctx text value) position
  | Text_append { place = { local = local_id; _ }; right; then_dropped; append = In_place; position } ->
      let current = kept ctx References (read ctx References local_id position) ~later:(Counted_tree.piece_writes right) in
      let added, made = piece ctx right in
      let appended = Ir.text_appended ctx.ir current added in
      if made then Ir.text_dropped ctx.ir added;
      stored ctx References local_id appended position;
      temporaries_dropped ctx then_dropped
  | Text_append { place = { local = local_id; _ }; right; then_dropped; append = Joined { old_held; old }; position } ->
      let current = kept ctx References (read ctx References local_id position) ~later:(Counted_tree.piece_writes right) in
      if old_held then Ir.text_shared ctx.ir current;
      let joined = pieces_joined ctx (current, false) (piece ctx right) in
      if old_held then Ir.text_dropped ctx.ir current;
      stored ~old_dropped:(old = Old_dropped) ctx References local_id joined position;
      temporaries_dropped ctx then_dropped
  | If { test; yes; no; _ } -> (
      match yes, no.statements with
      | { statements = [ Run { run = Integer { form = Integer_step { place = { local = local_id; _ }; step; trapped; _ }; position = Some position; _ }; then_dropped = [] } ]; holds = [] }, []
        when Hashtbl.mem ctx.locals (local_id) ->
          let c = Ir.integer_of_boolean ctx.ir (parted ctx boolean test) in
          let current = read ctx Integers local_id position in
          let operator = match step with Increment -> Add | Decrement -> Subtract in
          stored ctx Integers local_id (integer_operation ?into:(integer_variable ctx local_id) ctx operator current (Int c) position trapped) position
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
  | Loop { test_first; body; update; test_after; span; _ } -> loop ctx span ~test_first ~body ~update ~test_after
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
           Hashtbl.replace ctx.locals (item.local) (Reference_local r)
       | None -> Hashtbl.replace ctx.locals (item.local) (local_of_register loaded));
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

and fast_items ctx (access : Counted_tree.proved_access) : Ir.integer option =
  match ctx.fast_copy with
  | Some (span_id, items) when span_id = access.span_id -> Hashtbl.find_opt items access.proved_array.local
  | _ -> None

and limit_read ctx (limit : Counted_tree.limit) position : whole =
  match limit with
  | Constant_limit n -> Known n
  | Local_limit l -> read ctx Integers l.local position
  | Length_limit l -> Int (Ir.array_length ctx.ir (read ctx References l.local position))

and loop ctx (span : Counted_tree.span option) ~test_first ~body ~update ~test_after =
  match if ctx.fast_copy = None then span else None with
  | None -> loop_placed ctx ~test_first ~body ~update ~test_after
  | Some plan ->
      let position = plan.span_at in
      let checked_label = Ir.new_label ctx.ir and fast_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      let tested_next c =
        let next = Ir.new_label ctx.ir in
        Ir.terminate ctx.ir (Branch (c, next, checked_label));
        Ir.place ctx.ir next ~depth:ctx.depth
      in
      tested_next (Ir.compare ctx.ir Greater_or_equal (as_integer ctx (read ctx Integers plan.index.local position)) (Immediate 0l));
      List.iter
        (fun (a : Counted_tree.local) ->
          let length = Ir.array_length ctx.ir (read ctx References a.local position) in
          tested_next (Ir.compare ctx.ir Less_or_equal (as_integer ctx (limit_read ctx plan.limit position)) (Register length)))
        plan.arrays;
      place ctx fast_label;
      let items = Hashtbl.create 4 in
      List.iter (fun (a : Counted_tree.local) -> Hashtbl.replace items a.local (Ir.items_address ctx.ir (read ctx References a.local position))) plan.arrays;
      ctx.fast_copy <- Some (plan.span_id, items);
      Trap_census.copy_entered ctx.census;
      loop_placed ctx ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.census;
      ctx.fast_copy <- None;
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

let declared_callee (f : Counted_tree.func) : callee =
  let parameters =
    Long_lists.map
      (fun (p : Counted_tree.parameter) ->
        match class_of_held p.parameter_class with
        | Some r -> r
        | None -> refuse "a parameter of a kind other than an integer, a boolean, a string, a number or an array of them" (Some p.parameter_at))
      f.parameters
  in
  let result =
    match f.result with
    | None -> None
    | Some c -> (
        match class_of_held c with
        | Some r -> Some r
        | None -> refuse "a function's result of a kind other than an integer, a boolean, a string, a number or an array of them" (Some f.defined_at))
  in
  { label = f.name; parameters; result }

let callees (tree : Counted_tree.program) : (int, callee) Hashtbl.t =
  let functions = Hashtbl.create 16 in
  List.iter (fun (body : Counted_tree.function_body) -> Hashtbl.replace functions body.signature.func (declared_callee body.signature)) tree.functions;
  functions

let program ~(census : Trap_census.census) ~(inlining : Inline_decisions.t) ~functions (tree : Counted_tree.program) : program =
  let carried = Hashtbl.create 4 in
  let globals = Hashtbl.create 16 and bodies = Hashtbl.create 16 in
  List.iter (fun (f : Counted_tree.function_body) -> Hashtbl.replace bodies f.signature.func f) tree.functions;
  let words =
    List.filter_map
      (fun (l : Counted_tree.local) ->
        match Option.bind l.cls class_of_held with
        | Some c ->
            let key = l.local in
            let word = Printf.sprintf "%s.word%d" l.name key in
            Hashtbl.replace globals key { word; class_of = c };
            Some word
        | None -> None)
      tree.globals
  in
  let context part ~standalone =
    {
      ir = Ir.create ();
      part;
      inlining;
      context = (match standalone with Some f -> Inline_decisions.standalone inlining f | None -> Cold);
      copy_exit = None;
      functions;
      globals;
      census;
      carried;
      locals = Hashtbl.create 32;
      loops = [];
      depth = 0;
      place = None;
      fast_copy = None;
      bodies;
      temporaries = Hashtbl.create 16;
      holds = Hashtbl.create 16;
    }
  in
  let function_graph (body : Counted_tree.function_body) =
    let f = Hashtbl.find functions body.signature.func in
    let ctx = context (Function_body { result = f.result }) ~standalone:(Some body.signature) in
    Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
    let parameters = Array.of_list body.parameters in
    List.iteri
      (fun i c ->
        let local = local_of_register (Ir.parameter ctx.ir c i) in
        Hashtbl.replace ctx.locals (parameters.(i).Counted_tree.local) local)
      f.parameters;
    List.iter
      (fun ((parameter : Counted_tree.local), h) ->
        match Hashtbl.find_opt ctx.locals (parameter.local) with
        | Some (Reference_local r) ->
            Ir.text_shared ctx.ir r;
            hold_kept ctx h r
        | Some (Integer_local w) when parameter.cls = Some Dynamic -> hold_word_kept ctx h w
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
