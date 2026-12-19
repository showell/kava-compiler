open Ast
open Refusals
open Ast_places

type value =
  | Int of Ir.integer
  | Known of int64
  | Bool of Ir.boolean
  | Ref of Ir.reference
  | Dbl of Ir.double
  | Nothing
  | Unkept

type local = Integer_local of Ir.integer | Boolean_local of Ir.boolean | Reference_local of Ir.reference | Double_local of Ir.double

type loop = { exit_label : Ir.label; continue_label : Ir.label option }

type callee = { label : string; parameters : Ir.register_class list; result : Ir.register_class option; is_untyped : bool }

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
  proved_items : Ir.integer Program_facts.Node_table.t;
  bodies : (int, Counted_tree.function_body) Hashtbl.t;
  temporaries : (int, Ir.reference) Hashtbl.t;
  holds : (int, Ir.reference) Hashtbl.t;
}

let budget : If_conversion.budget = { light_truths = (function Value_kind.Boolean | Integer -> true | _ -> false); guarded_reads = false }

let constant_kind ctx binding =
  Option.map (fun (c : Constant_bindings.constant) -> c.kind) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding)

let kava_bug what = failwith ("x86 bug: " ^ what)

let place ctx label =
  if Ir.is_open ctx.ir then Ir.terminate ctx.ir (Ir.Jump label);
  Ir.place ctx.ir label ~depth:ctx.depth

let ended ctx terminator =
  Ir.terminate ctx.ir terminator;
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:ctx.depth

let void_read () = refuse "a void call's value read as a value" None

let unkept_read () = refuse "a value of a function with no result type" None

let as_integer ctx (v : value) : Ir.integer =
  match v with
  | Int r -> r
  | Known n -> Ir.constant ctx.ir n
  | Bool _ -> kava_bug "a boolean where an integer was wanted"
  | Ref _ -> kava_bug "a string where an integer was wanted"
  | Dbl _ -> kava_bug "a number where an integer was wanted"
  | Nothing -> void_read ()
  | Unkept -> unkept_read ()

let as_boolean (v : value) : Ir.boolean =
  match v with
  | Bool r -> r
  | Int _ | Known _ -> kava_bug "an integer where a boolean was wanted"
  | Ref _ -> kava_bug "a string where a boolean was wanted"
  | Dbl _ -> kava_bug "a number where a boolean was wanted"
  | Nothing -> void_read ()
  | Unkept -> unkept_read ()

let as_reference (v : value) : Ir.reference =
  match v with
  | Ref r -> r
  | Int _ | Known _ | Bool _ | Dbl _ -> kava_bug "an integer, a boolean or a number where a string was wanted"
  | Nothing -> void_read ()
  | Unkept -> unkept_read ()

let as_double ctx (v : value) : Ir.double =
  match v with
  | Dbl r -> r
  | Int r -> Ir.double_of_integer ctx.ir r
  | Known n -> Ir.double_constant ctx.ir (Int64.to_float n)
  | Bool _ | Ref _ -> kava_bug "a boolean or a string where a number was wanted"
  | Nothing -> void_read ()
  | Unkept -> unkept_read ()

let as_register ctx (c : Ir.register_class) (v : value) : Ir.register =
  match c with
  | Integer_class -> Integer_register (as_integer ctx v)
  | Boolean_class -> Boolean_register (as_boolean v)
  | Reference_class -> Reference_register (as_reference v)
  | Double_class -> Double_register (as_double ctx v)

let of_register (r : Ir.register) : value =
  match r with Integer_register r -> Int r | Boolean_register r -> Bool r | Reference_register r -> Ref r | Double_register r -> Dbl r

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
  match r, v with
  | Integer_register r, Known n -> ignore (Ir.constant ~into:r ctx.ir n)
  | Integer_register r, _ -> Ir.move ctx.ir r (as_integer ctx v)
  | Boolean_register r, _ -> Ir.boolean_move ctx.ir r (as_boolean v)
  | Reference_register r, _ -> Ir.reference_move ctx.ir r (as_reference v)
  | Double_register r, _ -> Ir.double_move ctx.ir r (as_double ctx v)

let rec item_layout (item : Kava_types.shape) : (Ir.item_layout * Ir.register_class) option =
  match item with
  | Whole I64 -> Some (Word, Integer_class)
  | Number -> Some (Word, Double_class)
  | Text -> Some (Word, Reference_class)
  | Boolean -> Some (Byte, Boolean_class)
  | Array_of inner -> Option.map (fun _ -> (Ir.Word, Ir.Reference_class)) (item_layout inner)
  | _ -> None

let class_of_kind (k : Value_kind.t option) : Ir.register_class option =
  match k with
  | Some Value_kind.Integer -> Some Integer_class
  | Some Value_kind.Boolean -> Some Boolean_class
  | Some Value_kind.Text -> Some Reference_class
  | Some Value_kind.Number -> Some Double_class
  | Some (Value_kind.Array item) when item_layout item <> None -> Some Reference_class
  | _ -> None

let array_layout facts (e : expression) : Ir.item_layout * Ir.register_class =
  match Node_kinds.natural facts e with
  | Some (Value_kind.Array item) -> (
      match item_layout item with
      | Some l -> l
      | None -> refuse "an array of items other than i64s, numbers, strings, booleans or such arrays (X3)" (expression_place e))
  | _ -> refuse "an item of something other than an array" (expression_place e)

let fits_int32 (n : int64) : bool = Int64.compare n (Int64.of_int32 Int32.min_int) >= 0 && Int64.compare n (Int64.of_int32 Int32.max_int) <= 0

let as_source ctx (v : value) : Ir.source =
  match v with Known n when fits_int32 n -> Ir.Immediate (Int64.to_int32 n) | _ -> Ir.Register (as_integer ctx v)

let rec writes (e : expression) : bool =
  match e with
  | Assign _ | Update _ | Call _ -> true
  | Unary { operand; _ } -> writes operand
  | Binary { left; right; _ } -> writes left || writes right
  | Logical (_, a, b) -> writes a || writes b
  | Conditional (a, b, c) -> writes a || writes b || writes c
  | _ -> false

let copied ctx (v : value) : value =
  match v with
  | Int r -> let d = Ir.integer_variable ctx.ir in Ir.move ctx.ir d r; Int d
  | Bool r -> let d = Ir.boolean_variable ctx.ir in Ir.boolean_move ctx.ir d r; Bool d
  | Ref r -> let d = Ir.reference_variable ctx.ir in Ir.reference_move ctx.ir d r; Ref d
  | Dbl r -> let d = Ir.double_variable ctx.ir in Ir.double_move ctx.ir d r; Dbl d
  | Known _ | Nothing | Unkept -> v

let kept ctx (v : value) ~(later : expression) : value = if writes later then copied ctx v else v

let writes_later (arguments : Counted_tree.expression list) : bool list =
  snd (List.fold_left (fun (seen, laters) (argument : Counted_tree.expression) -> (seen || writes argument.source, seen :: laters)) (false, []) (List.rev arguments))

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

let plain ?into ctx (operator : binary_operator) a b position : value =
  match arithmetic_operation operator, operator with
  | Some op, _ -> Int (Ir.arithmetic ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None, Remainder -> Int (Ir.remainder ?into ctx.ir (as_integer ctx a) (as_integer ctx b))
  | None, _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)

let integer_operation ?into ctx (operator : binary_operator) a b position ~is_wanted : value =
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

let read ctx binding position : value =
  let constant = Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding in
  match constant, Option.bind constant Constant_bindings.number with
  | Some { literal = Boolean b; kind = Value_kind.Boolean }, _ -> Bool (Ir.boolean_constant ctx.ir b)
  | Some { literal = Text s; _ }, _ -> Ref (Ir.text_constant ctx.ir s)
  | _, Some (Value_kind.Integer, v) -> Known (Int64.of_float v)
  | _, Some (Value_kind.Number, v) -> Dbl (Ir.double_constant ctx.ir v)
  | _, Some _ -> refuse "a number (f64)" (Some position)
  | _, None -> (
      match Hashtbl.find_opt ctx.locals (Binding.to_int binding), Hashtbl.find_opt ctx.globals (Binding.to_int binding) with
      | Some (Integer_local r), _ -> Int r
      | Some (Boolean_local r), _ -> Bool r
      | Some (Reference_local r), _ -> Ref r
      | Some (Double_local r), _ -> Dbl r
      | None, Some g -> of_register (Ir.global_load ctx.ir g.class_of g.word)
      | None, None -> refuse "a binding of a kind other than an integer or a boolean" (Some position))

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

let counted ctx ({ shares; kept } : Counted_tree.counted) (v : value) =
  match v with
  | Ref r -> (
      if shares then Ir.text_shared ctx.ir r;
      match kept with
      | Given_to_its_place -> ()
      | Until_statement_end t -> temporary_kept ctx t (own_copy ctx r)
      | Until_scope_end h -> hold_kept ctx h (own_copy ctx r))
  | Int _ | Known _ | Bool _ | Dbl _ | Nothing | Unkept -> ()

let text_item ctx items i layout : Ir.reference =
  match Ir.item_load ctx.ir Reference_class items i layout with
  | Reference_register r -> r
  | _ -> kava_bug "a string item read into another class"

let item_stored ctx ~is_text items i r layout =
  let old = if is_text then Some (text_item ctx items i layout) else None in
  Ir.item_store ctx.ir items i r layout;
  Option.iter (Ir.text_dropped ctx.ir) old

let stored ?(old_dropped = false) ctx binding (v : value) position =
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
  | Some (Integer_local r) -> (
      match v with
      | Known n -> ignore (Ir.constant ~into:r ctx.ir n)
      | Int d when Ir.integer_number d = Ir.integer_number r -> ()
      | _ -> Ir.move ctx.ir r (as_integer ctx v))
  | Some (Boolean_local r) -> Ir.boolean_move ctx.ir r (as_boolean v)
  | Some (Reference_local r) ->
      if old_dropped then Ir.text_dropped ctx.ir r;
      Ir.reference_move ctx.ir r (as_reference v)
  | Some (Double_local r) -> Ir.double_move ctx.ir r (as_double ctx v)
  | None -> (
      match Hashtbl.find_opt ctx.globals (Binding.to_int binding) with
      | Some g when old_dropped ->
          let old = as_reference (of_register (Ir.global_load ctx.ir g.class_of g.word)) in
          Ir.global_store ctx.ir g.word (as_register ctx g.class_of v);
          Ir.text_dropped ctx.ir old
      | Some g -> Ir.global_store ctx.ir g.word (as_register ctx g.class_of v)
      | None -> refuse "a write to a binding X2 doesn't compile" (Some position))

let node_place (e : Counted_tree.expression) : Lexer.source_position =
  match expression_place e.source with Some p -> p | None -> kava_bug "a node with no place"

let callee_place (e : Counted_tree.expression) : Lexer.source_position =
  match e.source with
  | Call { callee = Name (_, _, at); _ } -> at
  | Call { callee = Member { position; _ }; _ } | Call { position; _ } -> position
  | _ -> node_place e

let rec expression ctx (e : Counted_tree.expression) : value =
  match e.form with
  | Counted (c, inner) ->
      let v = expression ctx inner in
      counted ctx c v;
      v
  | _ -> lowered ctx e

and lowered ctx (e : Counted_tree.expression) : value =
  let facts = ctx.facts in
  let source = e.source in
  (match expression_place source with Some p -> ctx.place <- Some p | None -> ());
  match e.form with
  | Counted _ -> expression ctx e
  | Constant_text s -> Ref (Ir.text_constant ctx.ir s)
  | Integer_constant n -> Known n
  | Number_constant f -> Dbl (Ir.double_constant ctx.ir f)
  | Boolean_constant b -> Bool (Ir.boolean_constant ctx.ir b)
  | Read binding -> read ctx binding (node_place e)
  | Program_arguments -> Ref (Ir.program_arguments ctx.ir)
  | Unary (Negate, operand) when Counted_tree.is_number facts source -> Dbl (Ir.double_negated ctx.ir (as_double ctx (expression ctx operand)))
  | Unary (Plus, operand) when Counted_tree.is_number facts source -> Dbl (as_double ctx (expression ctx operand))
  | Unary (Plus, operand) -> integer_only ctx source (fun () -> expression ctx operand)
  | Unary (Not, operand) -> Bool (Ir.boolean_not ctx.ir (tested ctx operand))
  | Unary (Bit_not, operand) -> Int (Ir.bit_not ctx.ir (as_integer ctx (expression ctx operand)))
  | Unary (Negate, operand) ->
      integer_only ctx source (fun () ->
          let x = expression ctx operand in
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Negated, _) -> true | _ -> false in
          match Trap_census.found ctx.census (node_place e) ~is_wanted with
          | Some trap when Trap_census.is_written ctx.census trap None ->
              let d = Ir.negated ctx.ir (as_integer ctx x) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, Trap_census.trap_integer_type trap));
              Int d
          | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Elided; Int (Ir.negated ctx.ir (as_integer ctx x))
          | None -> Int (Ir.negated ctx.ir (as_integer ctx x)))
  | Unary _ -> refuse Counted_tree.other_expression (expression_place source)
  | Binary (Remainder, left, right) when Counted_tree.is_number facts source ->
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right.source) in
      let b = as_double ctx (expression ctx right) in
      Dbl (Ir.double_remainder ctx.ir a b)
  | Binary (((Add | Subtract | Multiply | Divide) as operator), left, right) when Counted_tree.is_number facts source ->
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right.source) in
      let b = as_double ctx (expression ctx right) in
      let op : Ir.double_arithmetic = match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide in
      Dbl (Ir.double_arithmetic ctx.ir op a b)
  | Binary (operator, left, right) when Node_kinds.is_comparison operator -> compared ctx operator left right (node_place e)
  | Binary (operator, left, right) ->
      integer_only ctx source (fun () ->
          let a = kept ctx (expression ctx left) ~later:right.source in
          let b = expression ctx right in
          integer_operation ctx operator a b (node_place e) ~is_wanted:is_operation_trap)
  | Joined_text (left, right) ->
      let a = piece ctx left ~later:(piece_source right) in
      let b = piece ctx right in
      Ref (pieces_joined ctx a b)
  | Template (first, pieces) ->
      let step acc (p, after) =
        let joined = pieces_joined ctx acc (piece ctx p) in
        if after = "" then (joined, true) else (pieces_joined ctx (joined, true) (Ir.text_constant ctx.ir after, false), true)
      in
      Ref (fst (List.fold_left step (Ir.text_constant ctx.ir first, false) pieces))
  | Text_of made -> Ref (fst (piece ctx (Made made)))
  | Text_length text -> Int (Ir.text_length ctx.ir (as_reference (expression ctx text)))
  | Text_slice { text; from; upto } ->
      let slice_end (x : Counted_tree.expression) : value =
        let rec literal (x : expression) =
          match x with
          | Number (f, _, _) when Float.is_integer f && Float.abs f < 9007199254740992.0 -> Some (Int64.of_float f)
          | Unary { operator = Negate; operand; _ } -> Option.map Int64.neg (literal operand)
          | _ -> None
        in
        match literal x.source with
        | Some n -> Known n
        | None when Node_kinds.natural facts x.source = Some Value_kind.Integer -> expression ctx x
        | None -> refuse "a string's slice of a number's end (X3)" (Some (callee_place e))
      in
      let s = let v = expression ctx text in as_reference (if writes from.source || writes upto.source then copied ctx v else v) in
      let a = as_integer ctx (kept ctx (slice_end from) ~later:upto.source) in
      let b = as_integer ctx (slice_end upto) in
      Ref (Ir.text_slice ctx.ir s a b)
  | Array_literal items ->
      let layout, c = array_layout facts source in
      let values = Long_lists.map (fun (x, later) -> let v = expression ctx x in if later then copied ctx v else v) (Long_lists.combine items (writes_later items)) in
      let a = Ir.array_new ctx.ir ~count:(List.length values) layout in
      let stored_items = Ir.items_address ctx.ir a in
      List.iteri (fun k v -> Ir.item_store ctx.ir stored_items (Ir.constant ctx.ir (Int64.of_int k)) (as_register ctx c v) layout) values;
      Ref a
  | Array_length array ->
      ignore (array_layout facts array.source);
      Int (Ir.array_length ctx.ir (as_reference (expression ctx array)))
  | Item { array; index } when Program_facts.Node_table.mem ctx.proved_items source ->
      let layout, c = array_layout facts array.source in
      let i = as_integer ctx (expression ctx index) in
      of_register (Ir.item_load ctx.ir c (Program_facts.Node_table.find ctx.proved_items source) i layout)
  | Item { array; index } ->
      let layout, c = array_layout facts array.source in
      let a = as_reference (kept ctx (expression ctx array) ~later:index.source) in
      let i = as_integer ctx (expression ctx index) in
      item_checked ctx (node_place e) ~stored:false a i;
      of_register (Ir.item_load ctx.ir c (Ir.items_address ctx.ir a) i layout)
  | Store_item { array; index; value; old } when Program_facts.Node_table.mem ctx.proved_items source ->
      let layout, c = array_layout facts array.source in
      let i = as_integer ctx (kept ctx (expression ctx index) ~later:value.source) in
      let r = as_register ctx c (expression ctx value) in
      item_stored ctx ~is_text:(old = Old_dropped) (Program_facts.Node_table.find ctx.proved_items source) i r layout;
      of_register r
  | Store_item { array; index; value; old } ->
      let layout, c = array_layout facts array.source in
      let a = let v = expression ctx array in as_reference (if writes index.source || writes value.source then copied ctx v else v) in
      let i = as_integer ctx (kept ctx (expression ctx index) ~later:value.source) in
      let v = expression ctx value in
      let r = as_register ctx c v in
      item_checked ctx (node_place e) ~stored:true a i;
      let at_length = Ir.compare ctx.ir Equal i (Register (Ir.array_length ctx.ir a)) in
      let push_label = Ir.new_label ctx.ir and store_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (at_length, push_label, store_label));
      Ir.place ctx.ir push_label ~depth:ctx.depth;
      Ir.array_push ctx.ir a r layout;
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir store_label ~depth:ctx.depth;
      item_stored ctx ~is_text:(old = Old_dropped) (Ir.items_address ctx.ir a) i r layout;
      place ctx done_label;
      of_register r
  | Push { array; value } ->
      let layout, c = array_layout facts array.source in
      let a = as_reference (kept ctx (expression ctx array) ~later:value.source) in
      Ir.array_push ctx.ir a (as_register ctx c (expression ctx value)) layout;
      Int (Ir.array_length ctx.ir a)
  | Joined_items { array; separator } ->
      if Node_kinds.natural facts separator.source <> Some Value_kind.Text then refuse "a join's separator other than a string" (Some (callee_place e));
      let a = as_reference (kept ctx (expression ctx array) ~later:separator.source) in
      Ref (Ir.array_join ctx.ir a (as_reference (expression ctx separator)))
  | Logical { operator = (And | Or) as operator; left; right } -> logical ctx e operator left right
  | Logical _ -> refuse "an expression other than an integer's or a boolean's" (expression_place source)
  | Conditional { test; arms } -> conditional ctx e test arms
  | Write { place = binding; value } ->
      let v = expression ctx value in
      stored ctx binding v (node_place e);
      v
  | Compound { place = binding; operator = (Add | Subtract | Multiply | Divide | Remainder) as operator; value }
    when Program_facts.binding_kind facts binding = Some Value_kind.Number ->
      let current = as_double ctx (kept ctx (read ctx binding (node_place e)) ~later:value.source) in
      let v = as_double ctx (expression ctx value) in
      let result =
        match operator with
        | Remainder -> Dbl (Ir.double_remainder ctx.ir current v)
        | _ ->
            let op : Ir.double_arithmetic = match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide in
            Dbl (Ir.double_arithmetic ctx.ir op current v)
      in
      stored ctx binding result (node_place e);
      result
  | Compound { place = binding; _ } when Program_facts.binding_kind facts binding <> Some Value_kind.Integer ->
      refuse "a compound assignment to something other than an integer or a string's `+=`" (Some (node_place e))
  | Compound { place = binding; operator; value } ->
      let current = kept ctx (read ctx binding (node_place e)) ~later:value.source in
      let v = expression ctx value in
      let result = integer_operation ?into:(integer_variable ctx binding) ctx operator current v (node_place e) ~is_wanted:is_compound_trap in
      stored ctx binding result (node_place e);
      result
  | Step { place = binding; step; fixity } when Program_facts.binding_kind facts binding = Some Value_kind.Number ->
      let current = as_double ctx (read ctx binding (node_place e)) in
      let before = match fixity with Postfix -> Some (copied ctx (Dbl current)) | Prefix -> None in
      let op : Ir.double_arithmetic = match step with Increment -> Double_add | Decrement -> Double_subtract in
      let after = Dbl (Ir.double_arithmetic ctx.ir op current (Ir.double_constant ctx.ir 1.0)) in
      stored ctx binding after (node_place e);
      (match before with Some b -> b | None -> after)
  | Step { place = binding; step; fixity } ->
      let current = read ctx binding (node_place e) in
      let before = match fixity with Postfix -> Some (copied ctx current) | Prefix -> None in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let after = integer_operation ?into:(integer_variable ctx binding) ctx operator current (Known 1L) (node_place e) ~is_wanted:is_step_trap in
      stored ctx binding after (node_place e);
      (match before with Some b -> b | None -> after)
  | Call { callee = binding; arguments } -> (
      match Hashtbl.find_opt ctx.functions (Binding.to_int binding) with
      | None -> refuse (Counted_tree.callee_text (match source with Call { callee; _ } -> callee | _ -> source)) (Some (node_place e))
      | Some f -> (
          if List.length arguments <> List.length f.parameters then refuse "a call with other than one argument for each parameter" (Some (node_place e));
          let read_literal b = Option.map (fun (c : Constant_bindings.constant) -> c.literal) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried b) in
          let given = match source with Call { arguments; _ } -> arguments | _ -> [] in
          match Inlining.plan ctx.inlining ~context:ctx.context ~in_start:(ctx.part = Entry) ~read_literal ~call:source binding given with
          | Some plan -> inlined ctx f binding plan arguments
          | None -> called ctx f arguments))
  | Builtin (((Div_trunc | Div_floor) as divided_by), [ a; b ]) -> integer_only ctx source (fun () -> divided ctx ~floored:(divided_by = Div_floor) a b (callee_place e))
  | Builtin (Wrap_i32, [ a ]) -> (
      match Node_kinds.natural facts a.source with
      | Some Value_kind.Integer ->
          (match Trap_census.found ctx.census (callee_place e) ~is_wanted:(function Trap.Integer_trap (Wrapped, _) -> true | _ -> false) with
           | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Kept
           | None -> kava_bug "a wrapI32 with no trap proved");
          Int (Ir.low_word ctx.ir (as_integer ctx (expression ctx a)))
      | _ -> refuse "wrapI32 of a number (f64) (X3)" (Some (callee_place e)))
  | Builtin (Math key, arguments) when Node_kinds.natural facts source = Some Value_kind.Number -> math_number ctx key arguments (node_place e)
  | Builtin (Math key, arguments) -> integer_only ctx source (fun () -> math ctx key arguments (node_place e))
  | Builtin (((To_i32 | To_i64) as converted), [ a ]) -> (
      let at = callee_place e in
      let name = if converted = To_i32 then "toI32" else "toI64" in
      let width : Kava_integers.integer_type = if converted = To_i32 then I32 else I64 in
      let is_converted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Converted, _) -> true | _ -> false in
      let messages trap =
        match ctx.census.messages trap with
        | Trap_texts.Conversion_message { before; after } -> (before, after)
        | _ -> kava_bug "a conversion trap with no conversion message"
      in
      match Trap_census.found ctx.census at ~is_wanted:is_converted with
      | Some trap -> (
          match a.form with
          | Builtin (Number_of_text, [ s ]) when Node_kinds.natural facts s.source = Some Value_kind.Text ->
              let v = Ir.number_of_text ctx.ir (as_reference (expression ctx s)) in
              let before, after = messages trap in
              Ir.converted_branch ctx.ir ctx.census trap ~before ~after v width;
              Int v
          | _ when Node_kinds.natural facts a.source = Some Value_kind.Integer ->
              let v = as_integer ctx (expression ctx a) in
              let before, after = messages trap in
              Ir.converted_branch ctx.ir ctx.census trap ~before ~after v width;
              Int v
          | _ when Counted_tree.is_number facts a.source ->
              let v = as_double ctx (expression ctx a) in
              let before, after = messages trap in
              Int (Ir.converted_number ctx.ir ctx.census trap ~before ~after v width)
          | _ -> refuse ("a " ^ name ^ " of something other than a number or an integer") (Some at))
      | None ->
          (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
           | Some trap -> Trap_census.kept ctx.census trap
           | None -> ());
          integer_only ctx a.source (fun () -> expression ctx a))
  | Builtin (To_number, [ a ]) ->
      (match Trap_census.found ctx.census (callee_place e) ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
       | Some trap -> Trap_census.kept ctx.census trap
       | None -> ());
      Dbl (as_double ctx (expression ctx a))
  | Builtin _ -> refuse (Counted_tree.callee_text (match source with Call { callee; _ } -> callee | _ -> source)) (Some (node_place e))

and piece_source (p : Counted_tree.piece) : expression =
  match p with Text_piece e | Made (Of_integer e | Of_boolean e | Of_number e | Of_value e) -> e.source

and piece ?later ctx (p : Counted_tree.piece) : Ir.reference * bool =
  let value (x : Counted_tree.expression) = let v = expression ctx x in match later with Some l -> kept ctx v ~later:l | None -> v in
  match p with
  | Text_piece x -> (as_reference (value x), false)
  | Made (Of_integer x) -> (Ir.integer_text ctx.ir (as_integer ctx (value x)), true)
  | Made (Of_boolean x) -> (Ir.boolean_text ctx.ir (as_boolean (value x)), false)
  | Made (Of_number x) -> (number_text ctx (as_double ctx (value x)), true)
  | Made (Of_value x) -> (
      match value x with
      | Bool b -> (Ir.boolean_text ctx.ir b, false)
      | Dbl d -> (number_text ctx d, true)
      | Ref _ | Nothing | Unkept -> refuse "a piece of a string other than a string, an integer, a boolean or a number" (expression_place x.source)
      | v -> (Ir.integer_text ctx.ir (as_integer ctx v), true))

and called ctx (f : callee) (arguments : Counted_tree.expression list) : value =
  let values = Long_lists.map (fun (x, later) -> let v = expression ctx x in if later then copied ctx v else v) (Long_lists.combine arguments (writes_later arguments)) in
  let registers = Long_lists.map (fun (c, v) -> as_register ctx c v) (Long_lists.combine f.parameters values) in
  match Ir.call ctx.ir f.label registers ~result:f.result with Some r -> of_register r | None -> if f.is_untyped then Unkept else Nothing

and inlined ctx (f : callee) binding (plan : Inlining.plan) (arguments : Counted_tree.expression list) : value =
  let definition = plan.copy.callee.definition in
  let body : Counted_tree.function_body =
    match Hashtbl.find_opt ctx.bodies (Binding.to_int binding) with Some b -> b | None -> kava_bug "an inlined function with no body in the counted tree"
  in
  let rec evaluated acc = function
    | [] -> List.rev acc
    | (((argument : Counted_tree.expression), (p : Inlining.argument)), later) :: rest -> (
        match p with
        | Fresh ->
            let v = expression ctx argument in
            evaluated ((p, Some (if later then copied ctx v else v)) :: acc) rest
        | Aliased _ | Constant _ -> evaluated ((p, None) :: acc) rest)
  in
  let values = evaluated [] (Long_lists.combine (Long_lists.combine arguments plan.arguments) (writes_later arguments)) in
  let classes = Array.of_list f.parameters in
  let carried_before = ref [] in
  let fresh_parameters = Hashtbl.create 8 in
  let bind i ((p : Inlining.argument), (value : value option)) =
    let parameter = Binding.nth definition.base i and c = classes.(i) in
    match p, value with
    | Aliased caller, _ -> (
        match Hashtbl.find_opt ctx.locals (Binding.to_int caller) with
        | Some local -> Hashtbl.replace ctx.locals (Binding.to_int parameter) local
        | None -> kava_bug "an aliased argument that is no local")
    | Constant literal, _ ->
        let kind = match c with Integer_class -> Value_kind.Integer | Boolean_class -> Value_kind.Boolean | Reference_class -> Value_kind.Text | Double_class -> Value_kind.Number in
        carried_before := (parameter, Constant_bindings.carried_now ctx.carried parameter) :: !carried_before;
        Constant_bindings.carry ctx.carried parameter { literal; kind }
    | Fresh, Some v ->
        Hashtbl.replace fresh_parameters (Binding.to_int parameter) ();
        let r = register_variable ctx c in
        moved_into ctx r v;
        Hashtbl.replace ctx.locals (Binding.to_int parameter) (local_of_register r)
    | Fresh, None -> kava_bug "a Fresh argument with no value"
  in
  List.iteri bind values;
  List.iter
    (fun (parameter, h) ->
      match Hashtbl.find_opt ctx.locals (Binding.to_int parameter) with
      | Some (Reference_local r) when Hashtbl.mem fresh_parameters (Binding.to_int parameter) ->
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
  match result with Some r -> of_register r | None -> if f.is_untyped then Unkept else Nothing

and divided ctx ~floored (a : Counted_tree.expression) (b : Counted_tree.expression) at : value =
  let a = as_integer ctx (kept ctx (expression ctx a) ~later:b.source) in
  let b = as_integer ctx (expression ctx b) in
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

and evaluated_in_order ctx (arguments : Counted_tree.expression list) : value list =
  Long_lists.map (fun (a, later) -> let v = expression ctx a in if later then copied ctx v else v) (Long_lists.combine arguments (writes_later arguments))

and math ctx key (arguments : Counted_tree.expression list) position : value =
  match key, evaluated_in_order ctx arguments with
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
  | _ -> refuse ("Math." ^ key ^ " of integers") (Some position)

and math_number ctx key (arguments : Counted_tree.expression list) position : value =
  let values = evaluated_in_order ctx arguments in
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
  match key, Long_lists.map (as_double ctx) values with
  | "sqrt", [ a ] -> Dbl (Ir.double_sqrt ir a)
  | "abs", [ a ] -> Dbl (magnitude a)
  | "trunc", [ a ] -> Dbl (truncated a)
  | "floor", [ a ] -> Dbl (floored a)
  | "ceil", [ a ] -> Dbl (ceiled a)
  | "round", [ a ] -> Dbl (rounded a)
  | ("min" | "max"), first :: rest -> Dbl (List.fold_left picked first rest)
  | _ -> refuse ("Math." ^ key ^ " of numbers") (Some position)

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

and integer_only ctx e run : value =
  match Node_kinds.natural ctx.facts e with
  | Some Value_kind.Integer -> run ()
  | Some Value_kind.Number -> refuse "a number (f64) operation" (expression_place e)
  | _ -> refuse "an operation on something other than integers" (expression_place e)

and tested ctx (e : Counted_tree.expression) : Ir.boolean =
  match Node_kinds.natural ctx.facts e.source with
  | Some Value_kind.Boolean -> as_boolean (expression ctx e)
  | Some Value_kind.Integer -> Ir.compare ctx.ir Unequal (as_integer ctx (expression ctx e)) (Immediate 0l)
  | Some Value_kind.Text -> Ir.compare ctx.ir Unequal (Ir.text_length ctx.ir (as_reference (expression ctx e))) (Immediate 0l)
  | Some Value_kind.Number -> Ir.double_truth ctx.ir (as_double ctx (expression ctx e))
  | None when Counted_tree.is_number ctx.facts e.source -> Ir.double_truth ctx.ir (as_double ctx (expression ctx e))
  | _ -> refuse "the truth of something other than an integer, a boolean, a string or a number" (expression_place e.source)

and part_tested ctx (p : Counted_tree.part) : Ir.boolean =
  let t = tested ctx p.run in
  temporaries_dropped ctx p.then_dropped;
  t

and part_value ctx (p : Counted_tree.part) : value =
  let v = expression ctx p.run in
  temporaries_dropped ctx p.then_dropped;
  v

and compared ctx operator (left : Counted_tree.expression) (right : Counted_tree.expression) position : value =
  match Node_kinds.compared ctx.facts ~operator left.source right.source with
  | Compared Value_kind.Integer ->
      let a = kept ctx (expression ctx left) ~later:right.source in
      let b = expression ctx right in
      Bool (Ir.compare ctx.ir (ir_comparison operator) (as_integer ctx a) (as_source ctx b))
  | Compared Value_kind.Boolean when operator = Strict_equal || operator = Strict_not_equal ->
      let a = kept ctx (expression ctx left) ~later:right.source in
      let b = expression ctx right in
      let equal = Ir.boolean_equal ctx.ir (as_boolean a) (as_boolean b) in
      Bool (if operator = Strict_equal then equal else Ir.boolean_not ctx.ir equal)
  | Never_equal ->
      ignore (expression ctx left);
      ignore (expression ctx right);
      Bool (Ir.boolean_constant ctx.ir (operator = Strict_not_equal))
  | Compared Value_kind.Text ->
      let a = as_reference (kept ctx (expression ctx left) ~later:right.source) in
      let b = as_reference (expression ctx right) in
      (match operator with
       | Strict_equal -> Bool (Ir.texts_equal ctx.ir a b)
       | Strict_not_equal -> Bool (Ir.boolean_not ctx.ir (Ir.texts_equal ctx.ir a b))
       | _ -> Bool (Ir.compare ctx.ir (ir_comparison operator) (Ir.text_order ctx.ir a b) (Immediate 0l)))
  | Compared Value_kind.Number ->
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right.source) in
      let b = as_double ctx (expression ctx right) in
      Bool (Ir.double_compare ctx.ir (ir_comparison operator) a b)
  | Compared _ -> refuse "a comparison of arrays, records, Maps or Sets (their identity)" (Some position)

and logical ctx (e : Counted_tree.expression) operator (left : Counted_tree.expression) (right : Counted_tree.part) : value =
  if Node_kinds.natural ctx.facts e.source <> Some Value_kind.Boolean then
    refuse "a logical of something other than booleans (its answer an operand: X3)" (expression_place e.source);
  match
    If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind:Value_kind.Boolean e.source
  with
  | Combined ->
      let l = as_boolean (kept ctx (Bool (tested ctx left)) ~later:right.run.source) in
      let r = part_tested ctx right in
      Bool (if operator = And then Ir.boolean_and ctx.ir l r else Ir.boolean_or ctx.ir l r)
  | Guarded_read -> refuse "a guarded item read (arrays: X3)" (expression_place e.source)
  | Branch | Integer_of_test _ | Selected ->
      let result = Ir.boolean_variable ctx.ir in
      let l = tested ctx left in
      Ir.boolean_move ctx.ir result l;
      let right_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (if operator = And then Branch (l, right_label, done_label) else Branch (l, done_label, right_label));
      Ir.place ctx.ir right_label ~depth:ctx.depth;
      Ir.boolean_move ctx.ir result (part_tested ctx right);
      place ctx done_label;
      Bool result

and conditional ctx (e : Counted_tree.expression) (test : Counted_tree.expression) (arms : Counted_tree.arms) : value =
  let kind =
    match Node_kinds.natural ctx.facts e.source with
    | Some ((Value_kind.Integer | Value_kind.Boolean | Value_kind.Text | Value_kind.Number) as k) -> k
    | None -> refuse "a conditional of no known kind" (expression_place e.source)
    | Some _ -> refuse "a conditional of something other than integers, booleans, strings or numbers (X3)" (expression_place e.source)
  in
  let as_kind (v : value) : value = if kind = Value_kind.Integer then Int (as_integer ctx v) else v in
  let plan = If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind e.source in
  let branched (yes : Counted_tree.part) (no : Counted_tree.part) =
    let t = tested ctx test in
    let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
    Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
    let result, assign =
      if kind = Value_kind.Integer then
        let r = Ir.integer_variable ctx.ir in
        (Int r, fun v -> Ir.move ctx.ir r (as_integer ctx v))
      else if kind = Value_kind.Text then
        let r = Ir.reference_variable ctx.ir in
        (Ref r, fun v -> Ir.reference_move ctx.ir r (as_reference v))
      else if kind = Value_kind.Number then
        let r = Ir.double_variable ctx.ir in
        (Dbl r, fun v -> Ir.double_move ctx.ir r (as_double ctx v))
      else
        let r = Ir.boolean_variable ctx.ir in
        (Bool r, fun v -> Ir.boolean_move ctx.ir r (as_boolean v))
    in
    Ir.place ctx.ir yes_label ~depth:ctx.depth;
    assign (part_value ctx yes);
    Ir.terminate ctx.ir (Jump done_label);
    Ir.place ctx.ir no_label ~depth:ctx.depth;
    assign (part_value ctx no);
    place ctx done_label;
    result
  in
  match arms, (if kind = Value_kind.Number then If_conversion.Branch else plan) with
  | Branched (yes, no), _ -> branched yes no
  | Selectable _, Integer_of_test { negated } ->
      let t = tested ctx test in
      let t = if negated then Ir.boolean_not ctx.ir t else t in
      if kind = Value_kind.Integer then Int (Ir.integer_of_boolean ctx.ir t) else Bool t
  | Selectable (yes, no), Selected ->
      let t = tested ctx test in
      let y = as_kind (expression ctx yes) in
      let n = as_kind (expression ctx no) in
      if kind = Value_kind.Integer then Int (Ir.integer_select ctx.ir t ~yes:(as_integer ctx y) ~no:(as_integer ctx n))
      else if kind = Value_kind.Text then Ref (Ir.reference_select ctx.ir t ~yes:(as_reference y) ~no:(as_reference n))
      else Bool (Ir.boolean_select ctx.ir t ~yes:(as_boolean y) ~no:(as_boolean n))
  | Selectable (yes, no), (Branch | Combined | Guarded_read) -> branched { run = yes; then_dropped = [] } { run = no; then_dropped = [] }

and declared ctx binding (value : Counted_tree.part) (held : Counted_tree.hold option) position =
  match Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding with
  | Some _ -> ()
  | None -> (
      match Program_facts.binding_kind ctx.facts binding with
      | Some k when class_of_kind (Some k) <> None && Hashtbl.mem ctx.globals (Binding.to_int binding) -> stored ctx binding (part_value ctx value) position
      | Some Value_kind.Integer ->
          let v = part_value ctx value in
          let r = Ir.integer_variable ctx.ir in
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Integer_local r);
          stored ctx binding v position
      | Some Value_kind.Boolean ->
          let v = part_value ctx value in
          let r = Ir.boolean_variable ctx.ir in
          Ir.boolean_move ctx.ir r (as_boolean v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Boolean_local r)
      | Some k when class_of_kind (Some k) = Some Reference_class ->
          let v = expression ctx value.run in
          let r = Ir.reference_variable ctx.ir in
          Ir.reference_move ctx.ir r (as_reference v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Reference_local r);
          Option.iter (fun h -> hold_kept ctx h r) held;
          temporaries_dropped ctx value.then_dropped
      | Some Value_kind.Number ->
          let v = part_value ctx value in
          let r = Ir.double_variable ctx.ir in
          Ir.double_move ctx.ir r (as_double ctx v);
          Hashtbl.replace ctx.locals (Binding.to_int binding) (Double_local r)
      | _ -> refuse "a binding of a kind other than an integer, a boolean, a string, a number or an array of them (X3)" (Some position))

and effect ctx (p : Counted_tree.part) =
  let run : Counted_tree.expression = match p.run.form with Step s -> { p.run with form = Step { s with fixity = Prefix } } | _ -> p.run in
  ignore (part_value ctx { p with run })

and loop_at ctx index : loop =
  match List.filteri (fun i _ -> i = index) ctx.loops with l :: _ -> l | [] -> kava_bug "an exit past every loop"

and block ctx (b : Counted_tree.block) =
  List.iter (statement ctx) b.statements;
  holds_left ctx b.holds

and statement ctx (s : Counted_tree.statement) =
  match s with
  | Print p -> (
      match expression ctx p.run with
      | Ref r ->
          Ir.print_line ctx.ir r;
          temporaries_dropped ctx p.then_dropped
      | _ -> refuse "print_line of a value other than a string" (expression_place p.run.source))
  | Run p -> effect ctx p
  | Declare { local; value; held; position } -> declared ctx local value held position
  | Text_write { place = binding; value; old; position } -> stored ~old_dropped:(old = Old_dropped) ctx binding (part_value ctx value) position
  | Text_append { place = binding; right; then_dropped; append = In_place; position } ->
      let current = as_reference (kept ctx (read ctx binding position) ~later:(piece_source right)) in
      let text, made = piece ctx right in
      let appended = Ir.text_appended ctx.ir current text in
      if made then Ir.text_dropped ctx.ir text;
      stored ctx binding (Ref appended) position;
      temporaries_dropped ctx then_dropped
  | Text_append { place = binding; right; then_dropped; append = Joined { old_held; old }; position } ->
      let current = as_reference (kept ctx (read ctx binding position) ~later:(piece_source right)) in
      if old_held then Ir.text_shared ctx.ir current;
      let joined = pieces_joined ctx (current, false) (piece ctx right) in
      if old_held then Ir.text_dropped ctx.ir current;
      stored ~old_dropped:(old = Old_dropped) ctx binding (Ref joined) position;
      temporaries_dropped ctx then_dropped
  | If { test; yes; no; source } -> (
      let is_target_local binding : bool = Hashtbl.mem ctx.locals (Binding.to_int binding) in
      match If_conversion.planned_step ctx.facts ~constant_kind:(constant_kind ctx) ~is_target_local source, source with
      | Test_added, If (_, Expression (Update { target = To_name (_, Local { binding; _ }, _); step; position; _ }), _) ->
          let c = Ir.integer_of_boolean ctx.ir (part_tested ctx test) in
          let current = read ctx binding position in
          let operator = match step with Increment -> Add | Decrement -> Subtract in
          stored ctx binding (integer_operation ?into:(integer_variable ctx binding) ctx operator current (Int c) position ~is_wanted:is_step_trap) position
      | _ ->
          let t = part_tested ctx test in
          let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
          Ir.place ctx.ir yes_label ~depth:ctx.depth;
          block ctx yes;
          Ir.terminate ctx.ir (Jump done_label);
          Ir.place ctx.ir no_label ~depth:ctx.depth;
          block ctx no;
          place ctx done_label)
  | Loop { test_first; body; update; test_after; source; _ } -> loop ctx source ~test_first ~body ~update ~test_after
  | Items { array; item; item_held; body; _ } ->
      let layout, c = array_layout ctx.facts array.run.source in
      let a = Ir.reference_variable ctx.ir in
      Ir.reference_move ctx.ir a (as_reference (part_value ctx array));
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
           let r = own_copy ctx (as_reference (of_register loaded)) in
           Ir.text_shared ctx.ir r;
           hold_kept ctx h r;
           Hashtbl.replace ctx.locals (Binding.to_int item) (Reference_local r)
       | None -> Hashtbl.replace ctx.locals (Binding.to_int item) (local_of_register loaded));
      block ctx body;
      ctx.loops <- List.tl ctx.loops;
      place ctx continue_label;
      ignore (Ir.arithmetic ~into:i ctx.ir Add i (Immediate 1l));
      Ir.terminate ctx.ir (Jump top);
      ctx.depth <- ctx.depth - 1;
      Ir.place ctx.ir exit_label ~depth:ctx.depth
  | Switch { discriminant; cases; _ } -> switched ctx discriminant cases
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
              let r = as_register ctx c (part_value ctx p) in
              released ctx releases;
              ended ctx (Return (Some r))
          | None -> refuse "an expression other than an integer's or a boolean's" ctx.place)
      | None, Entry -> kava_bug "a return at the top level")

and limit_read ctx (limit : expression) position : value =
  match limit with
  | Number (f, _, _) -> Known (Int64.of_float f)
  | Name (_, Local { binding; _ }, _) -> read ctx binding position
  | Member { receiver = Name (_, Local { binding; _ }, _); key = "length"; _ } -> Int (Ir.array_length ctx.ir (as_reference (read ctx binding position)))
  | _ -> kava_bug "a proved loop's limit of another form"

and loop ctx (source : statement) ~test_first ~body ~update ~test_after =
  let lays_out item = item_layout item <> None in
  match if Program_facts.Node_table.length ctx.proved_items = 0 then Loop_spans.of_loop ~lays_out ctx.facts source else None with
  | None -> loop_placed ctx ~test_first ~body ~update ~test_after
  | Some plan ->
      let position = match snd (statement_form source) with Some p -> p | None -> kava_bug "a proved loop with no place" in
      let checked_label = Ir.new_label ctx.ir and fast_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      let tested_next c =
        let next = Ir.new_label ctx.ir in
        Ir.terminate ctx.ir (Branch (c, next, checked_label));
        Ir.place ctx.ir next ~depth:ctx.depth
      in
      tested_next (Ir.compare ctx.ir Greater_or_equal (as_integer ctx (read ctx plan.index position)) (Immediate 0l));
      List.iter
        (fun a ->
          let length = Ir.array_length ctx.ir (as_reference (read ctx a position)) in
          tested_next (Ir.compare ctx.ir Less_or_equal (as_integer ctx (limit_read ctx plan.limit position)) (Register length)))
        plan.arrays;
      place ctx fast_label;
      let items = Long_lists.map (fun a -> (a, Ir.items_address ctx.ir (as_reference (read ctx a position)))) plan.arrays in
      List.iter
        (fun ((access : expression), a) -> Program_facts.Node_table.replace ctx.proved_items access (snd (List.find (fun (b, _) -> Binding.compare a b = 0) items)))
        plan.accesses;
      Trap_census.copy_entered ctx.census;
      loop_placed ctx ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.census;
      Program_facts.Node_table.reset ctx.proved_items;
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
      let c = part_tested ctx test in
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
   | Some test -> Ir.terminate ctx.ir (Branch (part_tested ctx test, top, exit_label))
   | None -> Ir.terminate ctx.ir (Jump top));
  ctx.depth <- ctx.depth - 1;
  Ir.place ctx.ir exit_label ~depth:ctx.depth

and switched ctx (discriminant : Counted_tree.part) (cases : Counted_tree.case list) =
  let kind =
    match Node_kinds.arm_kind ctx.facts discriminant.run.source with
    | Some ((Value_kind.Integer | Value_kind.Text) as k) -> k
    | _ -> refuse "a `switch` on something other than an integer or a string" (expression_place discriminant.run.source)
  in
  let matched : Counted_tree.expression -> Ir.boolean =
    match kind with
    | Value_kind.Text ->
        let d = Ir.reference_variable ctx.ir in
        Ir.reference_move ctx.ir d (as_reference (expression ctx discriminant.run));
        fun test -> Ir.texts_equal ctx.ir d (as_reference (expression ctx test))
    | _ ->
        let d = Ir.integer_variable ctx.ir in
        Ir.move ctx.ir d (as_integer ctx (expression ctx discriminant.run));
        fun test -> Ir.compare ctx.ir Equal d (as_source ctx (expression ctx test))
  in
  temporaries_dropped ctx discriminant.then_dropped;
  let exit_label = Ir.new_label ctx.ir in
  let labels = Long_lists.map (fun _ -> Ir.new_label ctx.ir) cases in
  List.iter2
    (fun (case : Counted_tree.case) case_label ->
      match case.test with
      | Some test -> (
          match Node_kinds.compared_kinds (Some kind) (Node_kinds.arm_kind ctx.facts test.run.source) with
          | Compared k when Value_kind.equal k kind ->
              let c = matched test.run in
              temporaries_dropped ctx test.then_dropped;
              let next = Ir.new_label ctx.ir in
              Ir.terminate ctx.ir (Branch (c, case_label, next));
              Ir.place ctx.ir next ~depth:ctx.depth
          | Never_equal -> ignore (part_value ctx test)
          | Compared _ -> refuse "a case of another kind than its discriminant" (expression_place test.run.source))
      | None -> ())
    cases labels;
  let default = List.fold_left2 (fun found (case : Counted_tree.case) l -> match found, case.test with None, None -> Some l | _ -> found) None cases labels in
  Ir.terminate ctx.ir (Jump (match default with Some l -> l | None -> exit_label));
  ctx.loops <- { exit_label; continue_label = None } :: ctx.loops;
  List.iter2
    (fun (case : Counted_tree.case) l ->
      place ctx l;
      block ctx case.body)
    cases labels;
  ctx.loops <- List.tl ctx.loops;
  place ctx exit_label

type program = { functions : (string * Ir.graph) list; entry : Ir.graph; words : string list }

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

let declared_callee (facts : Program_facts.t) binding (definition : declared_function) : callee =
  let position = Some definition.position in
  (match definition.parameters.binding with
   | Plain -> ()
   | Patterned { rest = Some _; _ } -> refuse "a function's rest parameter (X3)" position
   | Patterned { rest = None; _ } -> refuse "a function's parameter pattern or default" position);
  let f = snd (Program_facts.Binding_table.find facts.functions binding) in
  let signature = match f.signature with Some s -> s | None -> refuse "a function with no signature (no type written on its parameters or result)" position in
  let kinds = Program_facts.parameter_kinds f in
  if List.length kinds <> List.length definition.parameters.names then refuse "a function whose signature has no entry for each parameter" position;
  let parameters =
    Long_lists.map
      (fun (k, (p : parameter_name)) ->
        match class_of_kind k with Some c -> c | None -> refuse "a parameter of a kind other than an integer, a boolean, a string, a number or an array of them (X3)" (Some p.position))
      (Long_lists.combine kinds definition.parameters.names)
  in
  let result =
    match signature.result with
    | Void | Untyped -> None
    | Value shape -> (
        match class_of_kind (Value_kind.of_shape shape) with
        | Some c -> Some c
        | None -> refuse "a function's result of a kind other than an integer, a boolean, a string, a number or an array of them (X3)" position)
  in
  { label = definition.name; parameters; result; is_untyped = signature.result = Typing_facts.Untyped }

let callees (facts : Program_facts.t) : (int, callee) Hashtbl.t =
  let functions = Hashtbl.create 16 in
  List.iter
    (fun (binding, (f : Program_facts.top_function)) -> Hashtbl.replace functions (Binding.to_int binding) (declared_callee facts binding f.definition))
    (Counted_tree.top_functions facts);
  functions

let math_methods = [ "min"; "max"; "floor"; "ceil"; "round"; "trunc"; "abs"; "imul"; "sqrt" ]

let global_functions = [ "String"; "Number"; "toNumber"; "toI32"; "toI64"; "divTrunc"; "divFloor"; "wrapI32" ]

let unknown_builtins_refused (statements : statement list) =
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee; _ }) when is_print_line callee -> ()
      | Tree_nodes.An_expression (Call { callee = Member { receiver = Name ("Math", (Global _ | Undeclared), _); key; position = at; _ }; _ })
        when not (List.mem key math_methods) ->
          refuse ("Math." ^ key) (Some at)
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
  List.iter (fun (f : Counted_tree.function_body) -> Hashtbl.replace bodies (Binding.to_int f.binding) f) tree.functions;
  let names = top_level_names statements in
  let named = Global_uses.named facts.global_uses in
  let words =
    List.filter_map
      (fun binding ->
        let key = Binding.to_int binding in
        if Constant_bindings.constant facts.constant_bindings carried binding <> None then None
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
      proved_items = Program_facts.Node_table.create 8;
      bodies;
      temporaries = Hashtbl.create 16;
      holds = Hashtbl.create 16;
    }
  in
  let function_graph (body : Counted_tree.function_body) =
    let f = Hashtbl.find functions (Binding.to_int body.binding) in
    let ctx = context (Function_body { result = f.result }) ~standalone:(Some body.binding) in
    Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
    List.iteri
      (fun i c ->
        let local = local_of_register (Ir.parameter ctx.ir c i) in
        Hashtbl.replace ctx.locals (Binding.to_int (Binding.nth body.source.base i)) local)
      f.parameters;
    List.iter
      (fun (parameter, h) ->
        match Hashtbl.find_opt ctx.locals (Binding.to_int parameter) with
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
