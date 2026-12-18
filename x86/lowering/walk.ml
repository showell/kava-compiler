(* One walk of the typed tree into the IR (the X2 design's section 3), in
   kava's evaluation order (LANGUAGE.md 2.2: operands left to right,
   arguments in order, a compound's target read first), reading the
   lowering's facts: Node_kinds for each node's kind and each literal's,
   Constant_bindings for a name read as its literal, Trap_census for each
   check (Ir.trap_branch records Checked; an elided check is recorded
   Elided here, where nothing is written), If_conversion's plans under
   x86's budget. Every form X2's walk doesn't compile yet is refused by
   name (Refusals).

   X2 walks a program's top-level statements (the entry, Elf.entry) and
   its top-level functions, each its own graph: integers and booleans in
   its bindings, parameters and results, every integer operator,
   divTrunc, divFloor, wrapI32 and Math's integer methods, comparisons, the logicals
   and conditionals, if, while, do, for, break, continue, switch, return,
   calls of the program's own functions (recursion included) and
   console.log of integers, booleans and string literals. X3 adds strings
   held as values (a Reference register: a constant's address, a local, a
   parameter, a result, a .bss word), console.log of them, and their
   operations (a `+` and `+=` of strings, integers and booleans by
   kava's piece rule, `.length`, ===, !== and the code-unit order, truth,
   conditionals), each a runtime routine (Runtime) on the heap. A local is a
   register; a top-level binding a function names is a .bss word (its
   `<name>.word<n>` label), read and written there by every part; any
   other top-level binding is a register of the entry. *)

open Ast
open Refusals
open Ast_places

(* An expression's value: an integer register, an integer known when
   compiling (a literal or a constant, written as an immediate where one
   fits), or a boolean register. *)
type value =
  | Int of Ir.integer
  | Known of int64
  | Bool of Ir.boolean
  | Ref of Ir.reference  (* a string's address (X3) *)
  | Dbl of Ir.double  (* a number (X3's step 7) *)
  | Nothing  (* a void call's: typing refuses its use *)
  | Unkept  (* a call's of a function with no result type (Typing_facts.Untyped): X2 keeps no value of one *)

type local = Integer_local of Ir.integer | Boolean_local of Ir.boolean | Reference_local of Ir.reference | Double_local of Ir.double

(* A loop's or a switch's labels: where `break` goes, where `continue`
   goes (a switch has none), and the source's labels it carries. *)
type loop = { exit_label : Ir.label; continue_label : Ir.label option; labels : int list; scope_depth : int (* the scopes open at its entry: a way out releases every deeper one *) }

(* A function the walk compiles: its label (its name), its parameters'
   and result's classes (None for no value), and whether it has no result
   type and gives a value (typing's Untyped: a call's value is Unkept,
   where a void's is Nothing). *)
type callee = { label : string; parameters : Ir.register_class list; result : Ir.register_class option; is_untyped : bool }

(* A top-level binding a function names: its .bss word and its class. *)
type global = { word : string; class_of : Ir.register_class }

(* The part a walk builds: the entry, or a function returning [result]. *)
type part = Entry | Function_body of { result : Ir.register_class option }

type context = {
  ir : Ir.t;
  part : part;
  inlining : Inlining.t;
  mutable context : Inlining.context;  (* the inliner's context of the body walked now (a copy's own inside it) *)
  mutable copy_exit : (Ir.label * Ir.register option) option;  (* inside an inlined copy: where its `return` goes, and its result's register *)
  functions : (int, callee) Hashtbl.t;  (* by its binding's Binding.to_int *)
  globals : (int, global) Hashtbl.t;  (* by Binding.to_int *)
  facts : Program_facts.t;
  census : Trap_census.census;
  carried : Constant_bindings.carried;
  locals : (int, local) Hashtbl.t;  (* by Binding.to_int *)
  mutable loops : loop list;  (* innermost first *)
  mutable depth : int;  (* loop depth *)
  mutable place : Lexer.source_position option;  (* the last place met: a node that keeps none (`break`, `continue`) is refused there *)
  proved_items : Ir.integer Program_facts.Node_table.t;  (* inside a fast copy (Loop_spans): each proved access (its node, physically), its array's items address read before the loop *)
  counts : String_counts.t;
  mutable temporaries : Ir.reference list;  (* the statement's strings dropped at its end (String_counts' Drop_after), newest first *)
  mutable scopes : Ir.reference list list;  (* each open scope's counted strings, innermost first: a Holding local's register, a Held value's *)
  mutable copy_depth : int;  (* inside an inlined copy: the scopes open at its entry, which its return leaves open *)
  mutable statement_root : expression option;  (* the expression an expression statement or a for's update runs for its effect: the one place an assignment or a step compiles *)
}

(* x86's If_conversion budget: an integer's and a boolean's truth are a
   test and a setcc, cheap on every path (a number's joins in X3). *)
(* No guarded reads until x86 maps its guard word (the X3 design's 1b and
   section 4): a false guard's address must be readable. *)
let budget : If_conversion.budget = { light_truths = (function Value_kind.Boolean | Integer -> true | _ -> false); guarded_reads = false }

let constant_kind ctx binding =
  Option.map (fun (c : Constant_bindings.constant) -> c.kind) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding)

let kava_bug what = failwith ("x86 bug: " ^ what)

(* Places the block [label], the block before falling into it. *)
let place ctx label =
  if Ir.is_open ctx.ir then Ir.terminate ctx.ir (Ir.Jump label);
  Ir.place ctx.ir label ~depth:ctx.depth

(* Ends the block with [terminator]; what follows in the source (dead
   after a break) goes in a fresh block nothing jumps to. *)
let ended ctx terminator =
  Ir.terminate ctx.ir terminator;
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:ctx.depth

(* Typing refuses a void call's value wherever one is read
   (Typing_texts.void_value_refusal); a later hole meets this refusal. *)
let void_read () = refuse "a void call's value read as a value" None

(* An untyped function's value: typing lets it past, X2 keeps none. *)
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

(* A number's register: a number itself, or an integer widened (an i32 in
   a number's place, LANGUAGE.md 2.1, or toNumber's i64), exact. *)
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

(* A fresh variable of [c]'s class, its value [v] moved in. *)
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

(* An array's items as x86 lays them out, and an item's class: an i64 a
   word, a number its double (a word), a string or such an array its
   address (a word), a boolean a byte; an i32's and any other kind's are
   later steps (X3). *)
let rec item_layout (item : Kava_types.shape) : (Ir.item_layout * Ir.register_class) option =
  match item with
  | Whole I64 -> Some (Word, Integer_class)
  | Number -> Some (Word, Double_class)
  | Text -> Some (Word, Reference_class)
  | Boolean -> Some (Byte, Boolean_class)
  | Array_of inner -> Option.map (fun _ -> (Ir.Word, Ir.Reference_class)) (item_layout inner)
  | _ -> None

(* An integer's, a boolean's, a string's, a number's or such an array's
   class; other kinds have none yet. *)
let class_of_kind (k : Value_kind.t option) : Ir.register_class option =
  match k with
  | Some Value_kind.Integer -> Some Integer_class
  | Some Value_kind.Boolean -> Some Boolean_class
  | Some Value_kind.Text -> Some Reference_class
  | Some Value_kind.Number -> Some Double_class
  | Some (Value_kind.Array item) when item_layout item <> None -> Some Reference_class
  | _ -> None

(* The layout and the items' class of an array expression's kind, or a
   refusal by name. *)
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

(* Whether evaluating [e] can write a binding (an assignment, a step, a
   call): a value read before it is copied first, so it keeps what it read. *)
let rec writes (e : expression) : bool =
  match e with
  | Assign _ | Update _ | Call _ -> true
  | Unary { operand; _ } -> writes operand
  | Binary { left; right; _ } -> writes left || writes right
  | Logical (_, a, b) -> writes a || writes b
  | Conditional (a, b, c) -> writes a || writes b || writes c
  | _ -> false

(* Whether [e] is a number: typing's kind, or an expression typing leaves
   untyped that is made of number literals and + - * / alone (`-1.5`,
   `3 / 2 * 2`, `-0`), which JavaScript computes as a number (the step 7
   review's gap). *)
let rec is_number facts (e : expression) : bool =
  match Node_kinds.natural facts e with
  | Some Value_kind.Number -> true
  | Some _ -> false
  | None -> (
      match e with
      | Number _ -> true
      | Unary { operator = Negate | Plus; operand; _ } -> is_numeric facts operand
      | Binary { operator = Add | Subtract | Multiply | Divide; left; right; _ } -> is_numeric facts left && is_numeric facts right
      | _ -> false)

and is_numeric facts (e : expression) : bool = Node_kinds.natural facts e = Some Value_kind.Integer || is_number facts e

(* [v] copied into a fresh register, so a later write of what it read
   leaves it. *)
let copied ctx (v : value) : value =
  match v with
  | Int r -> let d = Ir.integer_variable ctx.ir in Ir.move ctx.ir d r; Int d
  | Bool r -> let d = Ir.boolean_variable ctx.ir in Ir.boolean_move ctx.ir d r; Bool d
  | Ref r -> let d = Ir.reference_variable ctx.ir in Ir.reference_move ctx.ir d r; Ref d
  | Dbl r -> let d = Ir.double_variable ctx.ir in Ir.double_move ctx.ir d r; Dbl d
  | Known _ | Nothing | Unkept -> v

(* [v] kept as it is now, when [later] could write what it reads. *)
let kept ctx (v : value) ~(later : expression) : value = if writes later then copied ctx v else v

(* For each argument, whether one after it writes (or is a spread): taken
   once from the end, not by a scan of the rest at each argument. *)
let writes_later (arguments : element list) : bool list =
  snd
    (List.fold_left
       (fun (seen, laters) argument -> (seen || (match argument with Single e -> writes e | Spread _ -> true), seen :: laters))
       (false, []) (List.rev arguments))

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

(* [a op b] of integers, unchecked. *)
let plain ?into ctx (operator : binary_operator) a b position : value =
  match arithmetic_operation operator, operator with
  | Some op, _ -> Int (Ir.arithmetic ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None, Remainder -> Int (Ir.remainder ?into ctx.ir (as_integer ctx a) (as_integer ctx b))
  | None, _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)

(* [a op b] of integers at [position], checked by the trap kava proved
   there that [is_wanted] picks: elided (recorded here) where the census
   says no check is written, else its check's branch (Ir.trap_branch).
   The result goes [into] a variable when one is given (a compound
   assignment's or a step's binding: a trap ends the program, so writing
   it before the check changes nothing a run can see). *)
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

(* The integer variable of [binding], for an operation to write [into]. *)
let integer_variable ctx binding : Ir.integer option =
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with Some (Integer_local r) -> Some r | _ -> None

(* ---- Counted strings (String_counts; the X3 design's step 10): its
   header's BACKENDS' OBLIGATIONS, the one list, carried out here: each
   string node's action where it is made, a statement's temporaries
   dropped at its end, a scope's strings at its end and at every way out
   of it. Runtime's rt.text_shared and rt.text_dropped keep
   every register and skip a constant (below rt.heap_base). ---- *)

(* [r] in a variable of its own, so a later write to the name it came from
   leaves the string its drop finds. *)
let own_copy ctx r =
  let k = Ir.reference_variable ctx.ir in
  Ir.reference_move ctx.ir k r;
  k

let dropped_later ctx r = ctx.temporaries <- r :: ctx.temporaries

(* The statement's temporaries dropped (its end: after an expression
   statement, a declaration, a test, an update, a return's value, a
   discriminant), oldest first. *)
let temporaries_dropped ctx =
  List.iter (Ir.text_dropped ctx.ir) (List.rev ctx.temporaries);
  ctx.temporaries <- []

let scope_entered ctx = ctx.scopes <- [] :: ctx.scopes

let held ctx r =
  match ctx.scopes with
  | scoped :: outer -> ctx.scopes <- (r :: scoped) :: outer
  | [] -> kava_bug "a string held outside every scope"

(* A scope's falling end: its strings dropped, newest first, the scope
   closed. *)
let scope_left ctx =
  match ctx.scopes with
  | scoped :: outer ->
      List.iter (Ir.text_dropped ctx.ir) scoped;
      ctx.scopes <- outer
  | [] -> kava_bug "a scope left that was never entered"

(* A way out (a break, a continue, a return): the strings of every scope
   deeper than [depth] dropped, the scopes left open for the walk. *)
let scopes_released ctx ~depth =
  let open_scopes = List.length ctx.scopes in
  List.iteri (fun i scoped -> if open_scopes - i > depth then List.iter (Ir.text_dropped ctx.ir) scoped) ctx.scopes

(* String node [e]'s action (String_counts' one decision) on its value. *)
let counted ctx (e : expression) (v : value) =
  match v with
  | Ref r -> (
      match String_counts.action ctx.counts e with
      | Nothing -> ()
      | Share -> Ir.text_shared ctx.ir r
      | Drop_after -> dropped_later ctx (own_copy ctx r)
      | Share_drop_after ->
          Ir.text_shared ctx.ir r;
          dropped_later ctx (own_copy ctx r)
      | Held -> held ctx (own_copy ctx r)
      | Share_held ->
          Ir.text_shared ctx.ir r;
          held ctx (own_copy ctx r))
  | Int _ | Known _ | Bool _ | Dbl _ | Nothing | Unkept -> ()

(* A part of an expression run on some paths only (a conditional's arm, a
   logical's right side): its temporaries dropped at its end, so no drop at
   the statement's end meets a string its path never made. Each is used
   inside the part (an arm's own value takes no Drop_after). *)
let region ctx run =
  let outer = ctx.temporaries in
  ctx.temporaries <- [];
  let v = run () in
  temporaries_dropped ctx;
  ctx.temporaries <- outer;
  v

(* Whether [binding]'s place counts its string (String_counts' Take): a
   Holding local or a global. *)
let is_counted_name ctx binding : bool =
  Program_facts.binding_kind ctx.facts binding = Some Value_kind.Text && String_counts.is_counted_name ctx.counts binding

(* Whether [binding] is a Holding string (a parameter, a for-of's name):
   it takes a unit where it is bound. *)
let is_holding_text ctx binding : bool =
  Program_facts.binding_kind ctx.facts binding = Some Value_kind.Text && String_counts.is_holding ctx.counts binding

(* The right side of [e], a counted name's append String_counts planned in
   place: `s += x` or `s = s + x`. *)
let appended_right ctx (e : expression) : expression option =
  match String_counts.append_plan ctx.counts e, e with
  | Some { in_place = true; _ }, Assign { operator = Combine Add; value; _ } -> Some value
  | Some { in_place = true; _ }, Assign { operator = Set; value = Binary { operator = Add; right; _ }; _ } -> Some right
  | _ -> None

(* Whether an assignment's [target] holds a string: a string name, or a
   string[]'s item. *)
let is_text_target ctx (target : target) : bool =
  match target with
  | To_name (_, Local { binding; _ }, _) -> Program_facts.binding_kind ctx.facts binding = Some Value_kind.Text
  | To_index { receiver; _ } -> Node_kinds.natural ctx.facts receiver = Some (Value_kind.Array Kava_types.Text)
  | _ -> false

(* Whether [receiver] is a string[] (its items counted). *)
let is_text_array ctx (receiver : expression) : bool = Node_kinds.natural ctx.facts receiver = Some (Value_kind.Array Kava_types.Text)

(* Item [i] of [items], a string's address. *)
let text_item ctx items i layout : Ir.reference =
  match Ir.item_load ctx.ir Reference_class items i layout with
  | Reference_register r -> r
  | _ -> kava_bug "a string item read into another class"

(* A string[]'s store at [i], below the length: the old item dropped after
   (the new one took its unit by its own action). *)
let item_stored ctx ~is_text items i r layout =
  let old = if is_text then Some (text_item ctx items i layout) else None in
  Ir.item_store ctx.ir items i r layout;
  Option.iter (Ir.text_dropped ctx.ir) old

(* [v] written to [binding]; a counted place's old string dropped (its
   new one took its unit by its own action: shared, or Owned and moved),
   but rt.append's ([appended]), which dropped or kept the old itself. *)
let stored ?(appended = false) ctx binding (v : value) position =
  let is_counted : bool = (not appended) && is_counted_name ctx binding in
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
  | Some (Integer_local r) -> (
      match v with
      | Known n -> ignore (Ir.constant ~into:r ctx.ir n)
      | Int d when Ir.integer_number d = Ir.integer_number r -> ()
      | _ -> Ir.move ctx.ir r (as_integer ctx v))
  | Some (Boolean_local r) -> Ir.boolean_move ctx.ir r (as_boolean v)
  | Some (Reference_local r) ->
      if is_counted then Ir.text_dropped ctx.ir r;
      Ir.reference_move ctx.ir r (as_reference v)
  | Some (Double_local r) -> Ir.double_move ctx.ir r (as_double ctx v)
  | None -> (
      match Hashtbl.find_opt ctx.globals (Binding.to_int binding) with
      | Some g when is_counted ->
          let old = as_reference (of_register (Ir.global_load ctx.ir g.class_of g.word)) in
          Ir.global_store ctx.ir g.word (as_register ctx g.class_of v);
          Ir.text_dropped ctx.ir old
      | Some g -> Ir.global_store ctx.ir g.word (as_register ctx g.class_of v)
      | None -> refuse "a write to a binding X2 doesn't compile" (Some position))

let is_console_log (e : expression) : bool =
  match e with Member { receiver = Name ("console", Global _, _); key = "log"; _ } -> true | _ -> false

let rec expression ctx (e : expression) : value =
  let v = lowered ctx e in
  counted ctx e v;
  v

and lowered ctx (e : expression) : value =
  let facts = ctx.facts in
  (match expression_place e with Some p -> ctx.place <- Some p | None -> ());
  match e with
  (* A string's assignment inside an expression: the memory facts read
     none (String_counts gives its value no unit and its name no value),
     and wasm refuses every assignment used as a value. An integer's, a
     boolean's or a number's holds no string, and compiles. *)
  | Assign { target; _ } when is_text_target ctx target && not (match ctx.statement_root with Some root -> root == e | None -> false) ->
      refuse "a string assignment used as a value" (expression_place e)
  | Number _ -> (
      match Node_kinds.literal facts e with
      | { kind = Value_kind.Integer; value } -> Known (Int64.of_float value)
      | { kind = Value_kind.Number; value } -> Dbl (Ir.double_constant ctx.ir value)
      | _ -> refuse "a number (f64)" (expression_place e))
  | Name ("Infinity", (Global _ | Undeclared), _) -> Dbl (Ir.double_constant ctx.ir Float.infinity)
  | Name ("NaN", (Global _ | Undeclared), _) -> Dbl (Ir.double_constant ctx.ir Float.nan)
  | Unary { operator = Negate; operand; _ } when is_number facts e ->
      Dbl (Ir.double_negated ctx.ir (as_double ctx (expression ctx operand)))
  | Unary { operator = Plus; operand; _ } when is_number facts e -> Dbl (as_double ctx (expression ctx operand))
  | Binary { operator = Remainder; left; right; _ } when is_number facts e ->
      (* JavaScript's remainder of numbers (rt.remainder): the dividend's sign. *)
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right) in
      let b = as_double ctx (expression ctx right) in
      Dbl (Ir.double_remainder ctx.ir a b)
  | Binary { operator = (Add | Subtract | Multiply | Divide) as operator; left; right; _ } when is_number facts e ->
      (* IEEE's arithmetic, each side a number or an i32 widened. *)
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right) in
      let b = as_double ctx (expression ctx right) in
      let op : Ir.double_arithmetic = match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide in
      Dbl (Ir.double_arithmetic ctx.ir op a b)
  | Boolean b -> Bool (Ir.boolean_constant ctx.ir b)
  | Name (_, Local { binding; _ }, position) -> read ctx binding position
  | Unary { operator = Plus; operand; _ } -> integer_only ctx e (fun () -> expression ctx operand)
  | Unary { operator = Not; operand; _ } -> Bool (Ir.boolean_not ctx.ir (tested ctx operand))
  | Unary { operator = Bit_not; operand; _ } -> Int (Ir.bit_not ctx.ir (as_integer ctx (expression ctx operand)))
  | Unary { operator = Negate; operand; position; _ } ->
      integer_only ctx e (fun () ->
          let x = expression ctx operand in
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Negated, _) -> true | _ -> false in
          match Trap_census.found ctx.census position ~is_wanted with
          | Some trap when Trap_census.is_written ctx.census trap None ->
              let d = Ir.negated ctx.ir (as_integer ctx x) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, Trap_census.trap_integer_type trap));
              Int d
          | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Elided; Int (Ir.negated ctx.ir (as_integer ctx x))
          | None -> Int (Ir.negated ctx.ir (as_integer ctx x)))
  | Binary { operator; left; right; position; _ } when Node_kinds.is_comparison operator -> compared ctx operator left right position
  | Binary { operator = Add; left; right; _ } when Node_kinds.natural facts e = Some Value_kind.Text ->
      let a = piece ctx left (kept ctx (expression ctx left) ~later:right) in
      let b = piece ctx right (expression ctx right) in
      Ref (pieces_joined ctx a b)
  | Member { receiver; key = "length"; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      Int (Ir.text_length ctx.ir (as_reference (expression ctx receiver)))
  | Member { receiver; key = "length"; _ } when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      ignore (array_layout facts receiver);
      Int (Ir.array_length ctx.ir (as_reference (expression ctx receiver)))
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> Ref (Ir.program_arguments ctx.ir)
  | Array_lit (items, position) -> (
      let layout, c = array_layout facts e in
      let singles = Long_lists.map (function Single x -> x | Spread (_, p) -> refuse "an array literal with a spread (X3)" (Some p)) items in
      ignore position;
      let laters = writes_later items in
      let values = Long_lists.map (fun (x, later) -> let v = expression ctx x in if later then copied ctx v else v) (Long_lists.combine singles laters) in
      let a = Ir.array_new ctx.ir ~count:(List.length values) layout in
      let items = Ir.items_address ctx.ir a in
      List.iteri (fun k v -> Ir.item_store ctx.ir items (Ir.constant ctx.ir (Int64.of_int k)) (as_register ctx c v) layout) values;
      Ref a)
  | Index { receiver; key; _ } when Program_facts.Node_table.mem ctx.proved_items e ->
      (* A read Loop_spans proved, in a fast copy: no check, the items
         address read before the loop (the receiver is a name: nothing to
         walk). *)
      let layout, c = array_layout facts receiver in
      let i = as_integer ctx (expression ctx key) in
      of_register (Ir.item_load ctx.ir c (Program_facts.Node_table.find ctx.proved_items e) i layout)
  | Index { receiver; key; position; _ } ->
      let layout, c = array_layout facts receiver in
      let a = as_reference (kept ctx (expression ctx receiver) ~later:key) in
      let i = as_integer ctx (expression ctx key) in
      item_checked ctx position ~stored:false a i;
      of_register (Ir.item_load ctx.ir c (Ir.items_address ctx.ir a) i layout)
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value; _ } when Program_facts.Node_table.mem ctx.proved_items e ->
      (* A store Loop_spans proved, in a fast copy: the index, the value,
         then the store inside the array, with no check and no append. *)
      let layout, c = array_layout facts receiver in
      let i = as_integer ctx (kept ctx (expression ctx key) ~later:value) in
      let r = as_register ctx c (expression ctx value) in
      item_stored ctx ~is_text:(is_text_array ctx receiver) (Program_facts.Node_table.find ctx.proved_items e) i r layout;
      of_register r
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value; position; _ } ->
      (* LANGUAGE.md 2.2's order: the receiver, the index, the value; then
         the check (past the length traps); at the length it appends. *)
      let layout, c = array_layout facts receiver in
      let a = let v = expression ctx receiver in as_reference (if writes key || writes value then copied ctx v else v) in
      let i = as_integer ctx (kept ctx (expression ctx key) ~later:value) in
      let v = expression ctx value in
      let r = as_register ctx c v in
      item_checked ctx position ~stored:true a i;
      let at_length = Ir.compare ctx.ir Equal i (Register (Ir.array_length ctx.ir a)) in
      let push_label = Ir.new_label ctx.ir and store_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (at_length, push_label, store_label));
      Ir.place ctx.ir push_label ~depth:ctx.depth;
      Ir.array_push ctx.ir a r layout;
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir store_label ~depth:ctx.depth;
      item_stored ctx ~is_text:(is_text_array ctx receiver) (Ir.items_address ctx.ir a) i r layout;
      place ctx done_label;
      of_register r
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single x ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      let layout, c = array_layout facts receiver in
      let a = as_reference (kept ctx (expression ctx receiver) ~later:x) in
      Ir.array_push ctx.ir a (as_register ctx c (expression ctx x)) layout;
      Int (Ir.array_length ctx.ir a)
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ Single a; Single b ]; position; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      (* An end is an integer, or a whole number written out (`slice(0, 20)`,
         `-5`): its integer (JavaScript's slice reads a whole number as
         one). Any other number's end is X3's. *)
      let slice_end (e : expression) : value =
        let rec literal (e : expression) =
          match e with
          | Number (f, _, _) when Float.is_integer f && Float.abs f < 9007199254740992.0 -> Some (Int64.of_float f)
          | Unary { operator = Negate; operand; _ } -> Option.map Int64.neg (literal operand)
          | _ -> None
        in
        match literal e with
        | Some n -> Known n
        | None when Node_kinds.natural facts e = Some Value_kind.Integer -> expression ctx e
        | None -> refuse "a string's slice of a number's end (X3)" (Some position)
      in
      let s = let v = expression ctx receiver in as_reference (if writes a || writes b then copied ctx v else v) in
      let from = as_integer ctx (kept ctx (slice_end a) ~later:b) in
      let upto = as_integer ctx (slice_end b) in
      Ref (Ir.text_slice ctx.ir s from upto)
  | Call { callee = Member { receiver; key = "join"; _ }; arguments = [ Single separator ]; position; _ }
    when Node_kinds.natural facts receiver = Some (Value_kind.Array Text) ->
      if Node_kinds.natural facts separator <> Some Value_kind.Text then refuse "a join's separator other than a string" (Some position);
      let a = as_reference (kept ctx (expression ctx receiver) ~later:separator) in
      Ref (Ir.array_join ctx.ir a (as_reference (expression ctx separator)))
  | Binary { operator; left; right; position; _ } ->
      integer_only ctx e (fun () ->
          let a = kept ctx (expression ctx left) ~later:right in
          let b = expression ctx right in
          integer_operation ctx operator a b position ~is_wanted:is_operation_trap)
  | Logical (((And | Or) as operator), left, right) -> logical ctx e operator left right
  | Conditional (test, yes, no) -> conditional ctx e test yes no
  | Assign { target = To_name (_, Local { binding; _ }, _); position; _ } when appended_right ctx e <> None ->
      (* A counted name's append String_counts planned in place (its one
         decision, append_plan): the place's own string, then the right
         side, joined by rt.append, which writes the place's block in place
         when it holds it alone and it has room, else makes a new one and
         drops the old. *)
      let right = Option.get (appended_right ctx e) in
      let current = as_reference (kept ctx (read ctx binding position) ~later:right) in
      let appended = Ref (Ir.text_appended ctx.ir current (as_reference (expression ctx right))) in
      stored ~appended:true ctx binding appended position;
      appended
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; position; _ } ->
      let v = expression ctx value in
      stored ctx binding v position;
      v
  | Assign { target = To_name (name, (Local { binding; _ } as slot), place); operator = Combine Add; value; position; _ }
    when Program_facts.binding_kind ctx.facts binding = Some Value_kind.Text ->
      let current = as_reference (kept ctx (expression ctx (Name (name, slot, place))) ~later:value) in
      (* The old string takes a unit while the right side runs when
         String_counts says so (a global a call there may give a new
         value), dropped once joined. *)
      let is_old_held : bool =
        String_counts.is_target_read_held ctx.counts e
        || (match String_counts.append_plan ctx.counts e with Some plan -> plan.old_held | None -> false)
      in
      if is_old_held then Ir.text_shared ctx.ir current;
      let joined = pieces_joined ctx (current, false) (piece ctx value (expression ctx value)) in
      if is_old_held then Ir.text_dropped ctx.ir current;
      stored ctx binding (Ref joined) position;
      Ref joined
  | Assign { target = To_name (name, (Local { binding; _ } as slot), place); operator = Combine ((Add | Subtract | Multiply | Divide | Remainder) as operator); value; position; _ }
    when Program_facts.binding_kind ctx.facts binding = Some Value_kind.Number ->
      (* A number's compound: IEEE's operation (%: rt.remainder), the target read first. *)
      let current = as_double ctx (kept ctx (expression ctx (Name (name, slot, place))) ~later:value) in
      let v = as_double ctx (expression ctx value) in
      let result =
        match operator with
        | Remainder -> Dbl (Ir.double_remainder ctx.ir current v)
        | _ ->
            let op : Ir.double_arithmetic = match operator with Add -> Double_add | Subtract -> Double_subtract | Multiply -> Double_multiply | _ -> Double_divide in
            Dbl (Ir.double_arithmetic ctx.ir op current v)
      in
      stored ctx binding result position;
      result
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine _; position; _ }
    when Program_facts.binding_kind ctx.facts binding <> Some Value_kind.Integer ->
      refuse "a compound assignment to something other than an integer or a string's `+=`" (Some position)
  | Assign { target = To_name (name, (Local { binding; _ } as slot), place); operator = Combine operator; value; position; _ } ->
      let current = kept ctx (expression ctx (Name (name, slot, place))) ~later:value in
      let v = expression ctx value in
      let result = integer_operation ?into:(integer_variable ctx binding) ctx operator current v position ~is_wanted:is_compound_trap in
      stored ctx binding result position;
      result
  | Update { target = To_name (name, (Local { binding; _ } as slot), place); step; fixity; position; _ }
    when Program_facts.binding_kind ctx.facts binding = Some Value_kind.Number ->
      (* A number's step: x + 1 or x - 1 in IEEE's arithmetic (-0 + 1 is 1). *)
      let current = as_double ctx (expression ctx (Name (name, slot, place))) in
      let before = match fixity with Postfix -> Some (copied ctx (Dbl current)) | Prefix -> None in
      let op : Ir.double_arithmetic = match step with Increment -> Double_add | Decrement -> Double_subtract in
      let after = Dbl (Ir.double_arithmetic ctx.ir op current (Ir.double_constant ctx.ir 1.0)) in
      stored ctx binding after position;
      (match before with Some b -> b | None -> after)
  | Update { target = To_name (name, (Local { binding; _ } as slot), place); step; fixity; position; _ } ->
      let current = expression ctx (Name (name, slot, place)) in
      let before = match fixity with Postfix -> Some (copied ctx current) | Prefix -> None in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let after = integer_operation ?into:(integer_variable ctx binding) ctx operator current (Known 1L) position ~is_wanted:is_step_trap in
      stored ctx binding after position;
      (match before with Some b -> b | None -> after)
  | Assign { position; _ } -> refuse "an assignment other than to a local binding (=, +=, -=, *=, %= and the bitwise ones)" (Some position)
  | Update { position; _ } -> refuse "a step of anything but a local binding" (Some position)
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; position; _ } when Hashtbl.mem ctx.functions (Binding.to_int binding) -> (
      let f = Hashtbl.find ctx.functions (Binding.to_int binding) in
      (* One argument for each parameter, before either path (a copy or a
         call) pairs them: typing refuses a missing one, and an extra one is
         refused here by name (the x23 review's F1). *)
      if List.length arguments <> List.length f.parameters then refuse "a call with other than one argument for each parameter" (Some position);
      let read_literal b = Option.map (fun (c : Constant_bindings.constant) -> c.literal) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried b) in
      match Inlining.plan ctx.inlining ~context:ctx.context ~in_start:(ctx.part = Entry) ~read_literal ~call:e binding arguments with
      | Some plan -> inlined ctx f plan arguments
      | None -> called ctx f arguments)
  | Call { callee = Name ((("divTrunc" | "divFloor") as name), (Global _ | Undeclared), at); arguments = [ Single a; Single b ]; _ } ->
      integer_only ctx e (fun () -> divided ctx ~floored:(name = "divFloor") a b at)
  | Call { callee = Name ("wrapI32", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } -> (
      match Node_kinds.natural ctx.facts a with
      | Some Value_kind.Integer ->
          (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Integer_trap (Wrapped, _) -> true | _ -> false) with
           | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Kept  (* it can't fire: Lower_traps.wrapped's outcome *)
           | None -> kava_bug "a wrapI32 with no trap proved");
          Int (Ir.low_word ctx.ir (as_integer ctx (expression ctx a)))
      | _ -> refuse "wrapI32 of a number (f64) (X3)" (Some at))
  | Call { callee = Member { receiver = Name ("Math", Global _, _); key; _ }; arguments; position; _ } when Node_kinds.natural facts e = Some Value_kind.Number ->
      math_number ctx key arguments position
  | Call { callee = Member { receiver = Name ("Math", Global _, _); key; _ }; arguments; position; _ } -> integer_only ctx e (fun () -> math ctx key arguments position)
  (* kava's conversions to an integer, their traps at the name (wasm's
     Lower: a number's is Checked; an integer's, Kept). x86 holds no number
     yet, but Number(s) under the scoped grammar is an exact integer
     (rt.number_of_text), so toI32(Number(s)) and toI64(Number(s)) read
     it as one, its range checked, the trap printing its value. *)
  | Call { callee = Name ((("toI32" | "toI64") as name), (Global _ | Undeclared), at); arguments = [ Single a ]; _ } -> (
      let is_converted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Converted, _) -> true | _ -> false in
      match Trap_census.found ctx.census at ~is_wanted:is_converted with
      | Some trap -> (
          match a with
          | Call { callee = Name ("Number", (Global _ | Undeclared), _); arguments = [ Single s ]; _ } when Node_kinds.natural facts s = Some Value_kind.Text ->
              let v = Ir.number_of_text ctx.ir (as_reference (expression ctx s)) in
              let before, after =
                match ctx.census.messages trap with
                | Trap_texts.Conversion_message { before; after } -> (before, after)
                | _ -> kava_bug "a conversion trap with no conversion message"
              in
              Ir.converted_branch ctx.ir ctx.census trap ~before ~after v (if name = "toI32" then I32 else I64);
              Int v
          | _ when Node_kinds.natural facts a = Some Value_kind.Integer ->
              (* An integer narrowed (an i64 to i32): checked on its value. *)
              let v = as_integer ctx (expression ctx a) in
              let before, after =
                match ctx.census.messages trap with
                | Trap_texts.Conversion_message { before; after } -> (before, after)
                | _ -> kava_bug "a conversion trap with no conversion message"
              in
              Ir.converted_branch ctx.ir ctx.census trap ~before ~after v (if name = "toI32" then I32 else I64);
              Int v
          | _ when is_number facts a ->
              (* A number: truncated, its check's branches (a fraction, NaN,
                 an infinity, or past the type's range) to a stub printing
                 its text. *)
              let v = as_double ctx (expression ctx a) in
              let before, after =
                match ctx.census.messages trap with
                | Trap_texts.Conversion_message { before; after } -> (before, after)
                | _ -> kava_bug "a conversion trap with no conversion message"
              in
              Int (Ir.converted_number ctx.ir ctx.census trap ~before ~after v (if name = "toI32" then I32 else I64))
          | _ -> refuse ("a " ^ name ^ " of something other than a number or an integer") (Some at))
      | None ->
          (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
           | Some trap -> Trap_census.kept ctx.census trap
           | None -> ());
          integer_only ctx a (fun () -> expression ctx a))
  | Call { callee = Name ("String", (Global _ | Undeclared), _); arguments = [ Single a ]; position; _ } ->
      (* String(x): its text by kava's piece rule (a number's -0 is "0"), a
         new string (Escapes' Stringified site), so not a string's own. *)
      if Node_kinds.natural facts a = Some Value_kind.Text then refuse "`String` of a string (its text is itself)" (Some position);
      Ref (fst (piece ctx a (expression ctx a)))
  | Call { callee = Name ("toNumber", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      (* toNumber keeps its value (exact), its trap Kept, as wasm's. *)
      (match Trap_census.found ctx.census at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
       | Some trap -> Trap_census.kept ctx.census trap
       | None -> ());
      Dbl (as_double ctx (expression ctx a))
  | Call { position; _ } -> refuse "a call of something other than the program's own functions, console.log, divTrunc, divFloor, wrapI32 and Math's integer methods" (Some position)
  | Text s -> Ref (Ir.text_constant ctx.ir s)
  | Template (parts, expressions, _) -> (
      (* Its first text, then each substitution's piece (kava's piece rule,
         each made as it is met, in order) joined with the text after it. *)
      match parts with
      | [] -> kava_bug "a template with no text"
      | first :: rest ->
          (* Each join past the first's is the next one's operand only,
             dropped once joined. *)
          let step acc e after =
            let joined = pieces_joined ctx acc (piece ctx e (expression ctx e)) in
            if after = "" then (joined, true) else (pieces_joined ctx (joined, true) (Ir.text_constant ctx.ir after, false), true)
          in
          Ref (fst (List.fold_left2 step (Ir.text_constant ctx.ir first, false) expressions rest)))
  | _ -> refuse "an expression other than an integer's or a boolean's" (expression_place e)

(* A call of [f]: its arguments in order, each kept from what a later one
   writes, then the call; its result's register, or Nothing for a void. *)
and called ctx (f : callee) arguments : value =
  let rec values acc laters arguments =
    match (arguments, laters) with
    | [], _ -> List.rev acc
    | Spread (_, p) :: _, _ -> refuse "a call with a spread argument" (Some p)
    | Single e :: rest, later :: laters ->
        let v = expression ctx e in
        values ((if later then copied ctx v else v) :: acc) laters rest
    | Single _ :: _, [] -> invalid_arg "Walk: an argument with no later-writes flag"
  in
  let arguments = Long_lists.map (fun (c, v) -> as_register ctx c v) (Long_lists.combine f.parameters (values [] (writes_later arguments) arguments)) in
  match Ir.call ctx.ir f.label arguments ~result:f.result with Some r -> of_register r | None -> if f.is_untyped then Unkept else Nothing

(* A copy of [f]'s body where it is called (Inlining's plan, the one home
   of which calls are copied, wasm's too): each argument by its plan, in
   order (Fresh: its value in a new register; Aliased: the caller's own
   local, which the body never writes; Constant: a literal every read of
   the parameter is), the body walked in the copy's context with its
   traps met again (Trap_census.copy_entered: each copy's outcome must be
   the function's own), each `return` a jump to the copy's exit with its
   value in the result's register. *)
and inlined ctx (f : callee) (plan : Inlining.plan) arguments : value =
  let definition = plan.copy.callee.definition in
  (* Every argument's value first, in order (a Fresh one copied, so a later
     argument's writes leave it), and only then the parameters bound: an
     argument may itself be a copy of the same function, which binds the
     same parameters. *)
  let rec evaluated acc = function
    | [] -> List.rev acc
    | (((argument : element), (p : Inlining.argument)), later) :: rest -> (
        match argument, p with
        | Spread (_, position), _ -> refuse "a call with a spread argument" (Some position)
        | Single e, Fresh ->
            let v = expression ctx e in
            evaluated ((argument, p, Some (if later then copied ctx v else v)) :: acc) rest
        | Single _, (Aliased _ | Constant _) -> evaluated ((argument, p, None) :: acc) rest)
  in
  let values = evaluated [] (Long_lists.combine (Long_lists.combine arguments plan.arguments) (writes_later arguments)) in
  let classes = Array.of_list f.parameters in
  let carried_before = ref [] in
  let bind i ((argument : element), (p : Inlining.argument), (value : value option)) =
    let binding = Binding.nth definition.base i and c = classes.(i) in
    let fresh (v : value) =
      let r = register_variable ctx c in
      moved_into ctx r v;
      Hashtbl.replace ctx.locals (Binding.to_int binding) (local_of_register r)
    in
    match argument, p, value with
    | Spread (_, position), _, _ -> refuse "a call with a spread argument" (Some position)
    | Single _, Aliased caller, _ -> (
        match Hashtbl.find_opt ctx.locals (Binding.to_int caller) with
        | Some local -> Hashtbl.replace ctx.locals (Binding.to_int binding) local
        | None -> kava_bug "an aliased argument that is no local")
    | Single _, Constant literal, _ ->
        let kind = match c with Integer_class -> Value_kind.Integer | Boolean_class -> Value_kind.Boolean | Reference_class -> Value_kind.Text | Double_class -> Value_kind.Number in
        carried_before := (binding, Constant_bindings.carried_now ctx.carried binding) :: !carried_before;
        Constant_bindings.carry ctx.carried binding { literal; kind }
    | Single _, Fresh, Some v -> fresh v
    | Single _, Fresh, None -> kava_bug "a Fresh argument with no value"
  in
  List.iteri bind values;
  (* The copy's own scope (its Holding strings) and its statements'
     temporaries apart from the caller's statement's (an argument's lives to
     the caller's statement's end); a Holding string parameter takes its
     unit at the copy's entry. *)
  let temporaries = ctx.temporaries and copy_depth = ctx.copy_depth in
  ctx.temporaries <- [];
  ctx.copy_depth <- List.length ctx.scopes;
  scope_entered ctx;
  List.iteri
    (fun i (_, (p : Inlining.argument), _) ->
      let binding = Binding.nth definition.base i in
      match p, Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
      | Fresh, Some (Reference_local r) when is_holding_text ctx binding ->
          Ir.text_shared ctx.ir r;
          held ctx r
      | _ -> ())
    values;
  let result : Ir.register option =
    Option.map (register_variable ctx) f.result
  in
  let exit_label = Ir.new_label ctx.ir in
  let outer_context = ctx.context and outer_exit = ctx.copy_exit in
  ctx.context <- plan.context;
  ctx.copy_exit <- Some (exit_label, result);
  Trap_census.copy_entered ctx.census;
  List.iter (statement ctx) definition.statements;
  scope_left ctx;
  Trap_census.copy_left ctx.census;
  ctx.context <- outer_context;
  ctx.copy_exit <- outer_exit;
  place ctx exit_label;
  ctx.copy_depth <- copy_depth;
  ctx.temporaries <- temporaries;
  List.iter (fun (binding, before) -> match before with Some c -> Constant_bindings.carry ctx.carried binding c | None -> Constant_bindings.dropped ctx.carried binding) !carried_before;
  match result with Some r -> of_register r | None -> if f.is_untyped then Unkept else Nothing

(* divTrunc(a, b) or divFloor(a, b) of integers, the trap kava proved at
   the name: the tests Trap_census.division_tests names (the divisor's zero
   test, an i32 quotient's overflow), recorded Checked once with them, or
   Elided when it writes none. *)
and divided ctx ~floored a b at : value =
  let a = as_integer ctx (kept ctx (expression ctx a) ~later:b) in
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

(* Math's methods of integers (typing proved the answer an integer): min
   and max by compare and select, in argument order; abs by a negation and
   a select, its Absolute trap checked on the answer (an i32's |-2^31|
   leaves its range); the roundings the integer itself; imul the low
   words' i32 product. *)
and math ctx key arguments position : value =
  let singles = Long_lists.map (function Single a -> a | Spread (_, p) -> refuse "a spread argument of Math's" (Some p)) arguments in
  let values = Long_lists.map (fun (a, later) -> let v = expression ctx a in if later then copied ctx v else v) (Long_lists.combine singles (writes_later arguments)) in
  match key, values with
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

(* Math of numbers (X3 step 7), JavaScript's answers by SSE2 alone (x86-64
   v1: no roundsd): sqrt by sqrtsd; abs the sign bit cleared; trunc below
   2^52 an integer's double made back, x's sign kept (trunc(-0.3) is -0),
   else x itself (NaN, the infinities, the integral); floor and ceil one
   from trunc where it passed x; round floor, plus one where x is at least
   half past it, x's sign kept (round(-0.5) is -0, round(0.49999999999999994)
   0); min and max NaN when either is, else the lesser or greater, and of
   equals (0 and -0) min's -0 and max's 0, by the bits or-ed or and-ed. *)
and math_number ctx key arguments position : value =
  let singles = Long_lists.map (function Single a -> a | Spread (_, p) -> refuse "a spread argument of Math's" (Some p)) arguments in
  let values = Long_lists.map (fun (a, later) -> let v = expression ctx a in if later then copied ctx v else v) (Long_lists.combine singles (writes_later arguments)) in
  let ir = ctx.ir in
  let word n = Ir.Register (Ir.constant ir n) in
  let bits x = Ir.double_bits ir x and of_bits b = Ir.double_of_bits ir b in
  let constant f = Ir.double_constant ir f in
  let magnitude x = of_bits (Ir.word_bitwise ir Word_and (bits x) (word Int64.max_int)) in
  let signed r x = of_bits (Ir.word_bitwise ir Word_or (bits r) (Register (Ir.word_bitwise ir Word_and (bits x) (word Int64.min_int)))) in
  (* A double from one of two blocks, [test] choosing. *)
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

(* An item's read (or, [stored], its store) at [position], checked by the
   trap kava proved there: the index unsigned against the length, always
   Checked here, as wasm's Lower_traps.item_checked records it (a read or
   store Loop_spans proved has none, in its fast copy). *)
and item_checked ctx position ~stored a i =
  let operation : Trap.item_operation = if stored then Stored else Indexed in
  match Trap_census.found ctx.census position ~is_wanted:(fun op -> op = Trap.Item_trap operation) with
  | None -> kava_bug "an item's read or store with no trap proved"
  | Some trap ->
      let message = match ctx.census.messages trap with Trap_texts.Outside_message s -> s | _ -> kava_bug "an item trap with no outside message" in
      Ir.trap_branch ctx.ir ctx.census trap ~message (Item_outside { index = i; array = a; stored })

(* A piece of a string's `+` (kava's piece rule, LANGUAGE.md): a string
   itself, an integer's decimal text, a boolean's "true" or "false", a
   number's text (rt.number_text: -0 is "0"); and whether it is a new
   string x86 made (an integer's or a number's text). *)
and piece ctx (operand : expression) (v : value) : Ir.reference * bool =
  match Node_kinds.natural ctx.facts operand with
  | Some Value_kind.Text -> (as_reference v, false)
  | Some Value_kind.Integer -> (Ir.integer_text ctx.ir (as_integer ctx v), true)
  | Some Value_kind.Boolean -> (Ir.boolean_text ctx.ir (as_boolean v), false)
  | Some Value_kind.Number -> (number_text ctx (as_double ctx v), true)
  | None when is_number ctx.facts operand -> (number_text ctx (as_double ctx v), true)
  | _ -> refuse "a piece of a string other than a string, an integer, a boolean or a number" (expression_place operand)

(* Two pieces joined into a new string, each x86 made itself (its flag:
   an integer's or a number's text, a join's own operand) dropped once
   joined, as its only use. *)
and pieces_joined ctx ((a, a_made) : Ir.reference * bool) ((b, b_made) : Ir.reference * bool) : Ir.reference =
  let joined = Ir.concatenated ctx.ir a b in
  if a_made then Ir.text_dropped ctx.ir a;
  if b_made then Ir.text_dropped ctx.ir b;
  joined

(* A number's text, JavaScript's String(n) (Number_text's routine). *)
and number_text ctx (d : Ir.double) : Ir.reference =
  match Ir.call ctx.ir Number_text.name [ Double_register d ] ~result:(Some Reference_class) with
  | Some (Reference_register r) -> r
  | _ -> kava_bug "rt.number_text with no string"

(* [run ()], where [e] is an integer: a number's or another kind's is X3's. *)
and integer_only ctx e run : value =
  match Node_kinds.natural ctx.facts e with
  | Some Value_kind.Integer -> run ()
  | Some Value_kind.Number -> refuse "a number (f64) operation" (expression_place e)
  | _ -> refuse "an operation on something other than integers" (expression_place e)

(* The truth of [e]: a boolean itself, an integer unless 0, a string
   unless empty, a number unless 0, -0 or NaN. *)
and tested ctx (e : expression) : Ir.boolean =
  match Node_kinds.natural ctx.facts e with
  | Some Value_kind.Boolean -> as_boolean (expression ctx e)
  | Some Value_kind.Integer -> Ir.compare ctx.ir Unequal (as_integer ctx (expression ctx e)) (Immediate 0l)
  | Some Value_kind.Text -> Ir.compare ctx.ir Unequal (Ir.text_length ctx.ir (as_reference (expression ctx e))) (Immediate 0l)
  | Some Value_kind.Number -> Ir.double_truth ctx.ir (as_double ctx (expression ctx e))
  | None when is_number ctx.facts e -> Ir.double_truth ctx.ir (as_double ctx (expression ctx e))
  | _ -> refuse "the truth of something other than an integer, a boolean, a string or a number" (expression_place e)

and compared ctx operator left right position : value =
  match Node_kinds.compared ctx.facts ~operator left right with
  | Compared Value_kind.Integer ->
      let a = kept ctx (expression ctx left) ~later:right in
      let b = expression ctx right in
      Bool (Ir.compare ctx.ir (ir_comparison operator) (as_integer ctx a) (as_source ctx b))
  | Compared Value_kind.Boolean when operator = Strict_equal || operator = Strict_not_equal ->
      let a = kept ctx (expression ctx left) ~later:right in
      let b = expression ctx right in
      let equal = Ir.boolean_equal ctx.ir (as_boolean a) (as_boolean b) in
      Bool (if operator = Strict_equal then equal else Ir.boolean_not ctx.ir equal)
  | Never_equal ->
      ignore (expression ctx left);
      ignore (expression ctx right);
      Bool (Ir.boolean_constant ctx.ir (operator = Strict_not_equal))
  | Compared Value_kind.Text ->
      (* JavaScript's: === by the texts, < and the rest in UTF-16 code-unit
         order (Runtime's rt.string_order), its -1, 0 or 1 against 0. *)
      let a = as_reference (kept ctx (expression ctx left) ~later:right) in
      let b = as_reference (expression ctx right) in
      (match operator with
       | Strict_equal -> Bool (Ir.texts_equal ctx.ir a b)
       | Strict_not_equal -> Bool (Ir.boolean_not ctx.ir (Ir.texts_equal ctx.ir a b))
       | _ -> Bool (Ir.compare ctx.ir (ir_comparison operator) (Ir.text_order ctx.ir a b) (Immediate 0l)))
  | Compared Value_kind.Number ->
      (* JavaScript's: every comparison with NaN false, but !== true; each
         side a number or an i32 widened. *)
      let a = as_double ctx (kept ctx (expression ctx left) ~later:right) in
      let b = as_double ctx (expression ctx right) in
      Bool (Ir.double_compare ctx.ir (ir_comparison operator) a b)
  | Compared _ -> refuse "a comparison of arrays, records, Maps or Sets (their identity)" (Some position)

and logical ctx e operator left right : value =
  (* JavaScript's `||` and `&&` answer an operand: Node_kinds names a
     logical Boolean only when both operands are. *)
  if Node_kinds.natural ctx.facts e <> Some Value_kind.Boolean then
    refuse "a logical of something other than booleans (its answer an operand: X3)" (expression_place e);
  match
    If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind:Value_kind.Boolean e
  with
  | Combined ->
      let l = as_boolean (kept ctx (Bool (tested ctx left)) ~later:right) in
      let r = tested ctx right in
      Bool (if operator = And then Ir.boolean_and ctx.ir l r else Ir.boolean_or ctx.ir l r)
  | Guarded_read -> refuse "a guarded item read (arrays: X3)" (expression_place e)
  | Branch | Integer_of_test _ | Selected ->
      let result = Ir.boolean_variable ctx.ir in
      let l = tested ctx left in
      Ir.boolean_move ctx.ir result l;
      let right_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (if operator = And then Branch (l, right_label, done_label) else Branch (l, done_label, right_label));
      Ir.place ctx.ir right_label ~depth:ctx.depth;
      Ir.boolean_move ctx.ir result (region ctx (fun () -> tested ctx right));
      place ctx done_label;
      Bool result

and conditional ctx e test yes no : value =
  let kind =
    match Node_kinds.natural ctx.facts e with
    | Some ((Value_kind.Integer | Value_kind.Boolean | Value_kind.Text | Value_kind.Number) as k) -> k
    | None -> refuse "a conditional of no known kind" (expression_place e)
    | Some _ -> refuse "a conditional of something other than integers, booleans, strings or numbers (X3)" (expression_place e)
  in
  let as_kind (v : value) : value = if kind = Value_kind.Integer then Int (as_integer ctx v) else v in
  (* A number's conditional branches: SSE2 has no select of a double. *)
  let plan = If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind e in
  (* An Owned string conditional (String_counts) branches: each arm makes
     its value on its own path. *)
  match if kind = Value_kind.Number || String_counts.is_owned_conditional ctx.counts e then If_conversion.Branch else plan with
  | Integer_of_test { negated } ->
      let t = tested ctx test in
      let t = if negated then Ir.boolean_not ctx.ir t else t in
      if kind = Value_kind.Integer then Int (Ir.integer_of_boolean ctx.ir t) else Bool t
  | Selected ->
      let t = tested ctx test in
      let y = as_kind (expression ctx yes) in
      let n = as_kind (expression ctx no) in
      if kind = Value_kind.Integer then Int (Ir.integer_select ctx.ir t ~yes:(as_integer ctx y) ~no:(as_integer ctx n))
      else if kind = Value_kind.Text then Ref (Ir.reference_select ctx.ir t ~yes:(as_reference y) ~no:(as_reference n))
      else Bool (Ir.boolean_select ctx.ir t ~yes:(as_boolean y) ~no:(as_boolean n))
  | Branch | Combined | Guarded_read ->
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
      assign (region ctx (fun () -> expression ctx yes));
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir no_label ~depth:ctx.depth;
      assign (region ctx (fun () -> expression ctx no));
      place ctx done_label;
      result

(* console.log: every argument evaluated, in order, before any is
   written; one space between, then a line break. Adjacent texts are
   joined when compiling. *)
(* The text of [e] when it is known compiling: a string literal, a
   top-level constant of one, or a `+` of such. *)
and known_text ctx (e : expression) : string option =
  match e with
  | Text s -> Some s
  | Name (_, Local { binding; _ }, _) -> (
      match Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding with
      | Some { literal = Text s; _ } -> Some s
      | _ -> None)
  | Binary { operator = Add; left; right; _ } when Node_kinds.natural ctx.facts e = Some Value_kind.Text -> (
      match known_text ctx left, known_text ctx right with Some a, Some b -> Some (a ^ b) | _ -> None)
  | _ -> None

(* node's console.log formats by its first argument when that is a string
   and more arguments follow (util.format): a `%` before one of s d i f j o
   O c or % is a directive, which x86 doesn't write, so a first string whose
   text is known compiling and holds one is refused by name. A `%` before
   any other letter, at the end, or with nothing after the string is
   written as it is (x86/tests/console-percent.kava). A first string made
   at run time is written as it is, as wasm writes it (queued for Steve:
   kava's rule for one that holds a directive). *)
and format_refused ctx (arguments : element list) position =
  match arguments with
  | Single first :: _ :: _ when Node_kinds.natural ctx.facts first = Some Value_kind.Text || (match first with Text _ -> true | _ -> false) -> (
      let directive s =
        let n = String.length s in
        let rec at k = k + 1 < n && ((s.[k] = '%' && String.contains "sdifjoOc%" s.[k + 1]) || at (k + 1)) in
        at 0
      in
      match known_text ctx first with
      | Some s when not (directive s) -> ()
      | Some _ -> refuse "console.log format directives (`%`)" (Some position)
      | None -> ())
  | _ -> ()

and printed ctx (arguments : element list) position =
  format_refused ctx arguments position;
  let rec values acc laters arguments =
    match (arguments, laters) with
    | [], _ -> List.rev acc
    | Spread (_, p) :: _, _ -> refuse "console.log of a spread argument" (Some p)
    | Single (Text s) :: rest, _ :: laters -> values (`Text s :: acc) laters rest
    | Single _ :: _, [] -> invalid_arg "Walk: an argument with no later-writes flag"
    | Single e :: rest, later :: laters ->
        (* A step's or an assignment's kind is its binding's (None here);
           the walk refuses any other kind where it reads one. *)
        (match Node_kinds.natural ctx.facts e with
         | Some (Value_kind.Integer | Value_kind.Boolean | Value_kind.Text | Value_kind.Number) | None -> ()
         | Some _ -> refuse "console.log of anything but integers, booleans, strings and numbers" (match expression_place e with Some p -> Some p | None -> Some position));
        let v = expression ctx e in
        let v = if later then copied ctx v else v in
        values (`Value v :: acc) laters rest
  in
  let pieces = values [] (writes_later arguments) arguments in
  let pending = Buffer.create 16 in
  let flush () = if Buffer.length pending > 0 then begin Ir.print_text ctx.ir (Buffer.contents pending); Buffer.clear pending end in
  List.iteri
    (fun i piece ->
      if i > 0 then Buffer.add_char pending ' ';
      match piece with
      | `Text s -> Buffer.add_string pending s
      | `Value (Bool b) -> flush (); Ir.print_boolean ctx.ir b
      | `Value (Ref r) -> flush (); Ir.print_string ctx.ir r
      | `Value (Dbl d) ->
          (* console.log writes -0 as "-0" (node's inspect), where its text is "0". *)
          flush ();
          let negative_zero = Ir.compare ctx.ir Equal (Ir.double_bits ctx.ir d) (Register (Ir.constant ctx.ir Int64.min_int)) in
          let zero_label = Ir.new_label ctx.ir and text_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (negative_zero, zero_label, text_label));
          Ir.place ctx.ir zero_label ~depth:ctx.depth;
          Ir.print_text ctx.ir "-0";
          Ir.terminate ctx.ir (Jump done_label);
          Ir.place ctx.ir text_label ~depth:ctx.depth;
          let text = number_text ctx d in
          Ir.print_string ctx.ir text;
          Ir.text_dropped ctx.ir text;
          place ctx done_label
      | `Value Nothing -> refuse "console.log of a void call's value" (Some position)
      | `Value Unkept -> refuse "console.log of a value of a function with no result type" (Some position)
      | `Value v -> flush (); Ir.print_integer ctx.ir (as_integer ctx v))
    pieces;
  Buffer.add_char pending '\n';
  flush ()

and declared ctx (d : declarator) =
  match d.pattern, d.init with
  | Leaf (To_name (_, Local { binding; _ }, _)), Some init -> (
      match Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding with
      | Some _ -> ()  (* a top-level constant: every read is its literal *)
      | None -> (
          match Program_facts.binding_kind ctx.facts binding with
          | Some k when class_of_kind (Some k) <> None && Hashtbl.mem ctx.globals (Binding.to_int binding) -> stored ctx binding (expression ctx init) d.position
          | Some Value_kind.Integer ->
              let v = expression ctx init in
              let r = Ir.integer_variable ctx.ir in
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Integer_local r);
              stored ctx binding v d.position
          | Some Value_kind.Boolean ->
              let v = expression ctx init in
              let r = Ir.boolean_variable ctx.ir in
              Ir.boolean_move ctx.ir r (as_boolean v);
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Boolean_local r)
          | Some k when class_of_kind (Some k) = Some Reference_class ->
              let v = expression ctx init in
              let r = Ir.reference_variable ctx.ir in
              Ir.reference_move ctx.ir r (as_reference v);
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Reference_local r);
              (* A Holding string: its unit (its value's action) held by its scope. *)
              if is_counted_name ctx binding then held ctx r
          | Some Value_kind.Number ->
              let v = expression ctx init in
              let r = Ir.double_variable ctx.ir in
              Ir.double_move ctx.ir r (as_double ctx v);
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Double_local r)
          | _ -> refuse "a binding of a kind other than an integer, a boolean, a string, a number or an array of them (X3)" (Some d.position)))
  | _ -> refuse "a declaration other than one name with its value" (Some d.position)

(* [e] for its effect alone, its value unread: a step in its prefix form,
   so no copy of the value before is kept. *)
and effect ctx (e : expression) =
  let e = match e with Update u -> Update { u with fixity = Prefix } | _ -> e in
  ctx.statement_root <- Some e;
  ignore (expression ctx e)

and labelled ctx label =
  match List.find_opt (fun l -> List.mem label l.labels) ctx.loops with
  | Some l -> l
  | None -> refuse "a labelled `break` out of a statement other than a loop" ctx.place

and statement ctx (s : statement) =
  (match snd (statement_form s) with Some p -> ctx.place <- Some p | None -> ());
  match s with
  | Expression (Call { callee; arguments; position; _ }) when is_console_log callee ->
      printed ctx arguments position;
      temporaries_dropped ctx
  | Expression e ->
      effect ctx e;
      temporaries_dropped ctx
  | Declare ((Let | Const), declarators) ->
      List.iter (declared ctx) declarators;
      temporaries_dropped ctx
  | If (test, yes, no) -> (
      let is_target_local binding : bool = Hashtbl.mem ctx.locals (Binding.to_int binding) in
      match If_conversion.planned_step ctx.facts ~constant_kind:(constant_kind ctx) ~is_target_local s, yes with
      | Test_added, Expression (Update { target = To_name (name, (Local { binding; _ } as slot), place); step; position; _ }) ->
          let c = Ir.integer_of_boolean ctx.ir (tested ctx test) in
          temporaries_dropped ctx;
          let current = expression ctx (Name (name, slot, place)) in
          let operator = match step with Increment -> Add | Decrement -> Subtract in
          stored ctx binding (integer_operation ?into:(integer_variable ctx binding) ctx operator current (Int c) position ~is_wanted:is_step_trap) position
      | _ ->
          let t = tested ctx test in
          temporaries_dropped ctx;
          let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
          Ir.place ctx.ir yes_label ~depth:ctx.depth;
          statement ctx yes;
          Ir.terminate ctx.ir (Jump done_label);
          Ir.place ctx.ir no_label ~depth:ctx.depth;
          statement ctx no;
          place ctx done_label)
  | While { test; body; order = Test_first; labels } -> loop ctx s ~labels ~test_first:(Some test) ~body ~update:None ~test_after:None
  | While { test; body; order = Test_after; labels } -> loop ctx s ~labels ~test_first:None ~body ~update:None ~test_after:(Some test)
  | For { init; test; update; body; labels; _ } ->
      (* Its own scope: a Holding name its init declares is the loop's, dropped
         where the loop ends, never by a scope around it on a path that
         skipped the loop. *)
      scope_entered ctx;
      statement ctx init;
      loop ctx s ~labels ~test_first:test ~body ~update ~test_after:None;
      scope_left ctx
  | Block_statement { statements; _ } ->
      scope_entered ctx;
      List.iter (statement ctx) statements;
      scope_left ctx
  | Break None -> (
      match ctx.loops with
      | l :: _ ->
          scopes_released ctx ~depth:l.scope_depth;
          ended ctx (Jump l.exit_label)
      | [] -> kava_bug "a break outside a loop")
  | Break (Some label) ->
      let l = labelled ctx label in
      scopes_released ctx ~depth:l.scope_depth;
      ended ctx (Jump l.exit_label)
  | Continue None -> (
      match List.find_opt (fun l -> l.continue_label <> None) ctx.loops with
      | Some { continue_label = Some c; scope_depth; _ } ->
          scopes_released ctx ~depth:scope_depth;
          ended ctx (Jump c)
      | _ -> kava_bug "a continue outside a loop")
  | Continue (Some _) -> refuse "a labelled `continue` (no program needs one)" ctx.place
  | Labelled (_, inner) -> statement ctx inner
  | Switch { discriminant; cases; _ } -> switched ctx discriminant cases
  | Empty -> ()
  | Function_declaration { slot = Local { binding; _ }; _ } when ctx.part = Entry && Hashtbl.mem ctx.functions (Binding.to_int binding) -> ()
  | Return e -> (
      match ctx.copy_exit, ctx.part with
      | Some (exit, result), _ ->
          (match result, e with
           | Some r, _ -> (
               moved_into ctx r (expression ctx e))
           | None, Undefined -> ()
           | None, e -> effect ctx e);
          (* The value made (a borrowed string shared by its Take), then its
             temporaries dropped and the copy's scopes released. *)
          temporaries_dropped ctx;
          scopes_released ctx ~depth:ctx.copy_depth;
          ended ctx (Jump exit)
      | None, part ->
      match part with
      | Function_body { result = None } ->
          (match e with Undefined -> () | e -> effect ctx e);
          temporaries_dropped ctx;
          scopes_released ctx ~depth:0;
          ended ctx (Return None)
      | Function_body { result = Some c } ->
          let r = as_register ctx c (expression ctx e) in
          temporaries_dropped ctx;
          scopes_released ctx ~depth:0;
          ended ctx (Return (Some r))
      | Entry -> let form, place = statement_form s in refuse form place)
  | For_of { labels; pattern = Leaf (To_name (_, Local { binding; _ }, _)); iterable; body; _ } ->
      (* An index loop over the array (the X3 design's section 4): each trip
         reads the length and the item again, as JavaScript's iterator
         does, so a push through another name under the loop is seen. *)
      let layout, c = array_layout ctx.facts iterable in
      let a = Ir.reference_variable ctx.ir in
      Ir.reference_move ctx.ir a (as_reference (expression ctx iterable));
      temporaries_dropped ctx;
      let i = Ir.integer_variable ctx.ir in
      ignore (Ir.constant ~into:i ctx.ir 0L);
      let top = Ir.new_label ctx.ir and body_label = Ir.new_label ctx.ir and continue_label = Ir.new_label ctx.ir and exit_label = Ir.new_label ctx.ir in
      ctx.depth <- ctx.depth + 1;
      place ctx top;
      let more = Ir.compare ctx.ir Less i (Register (Ir.array_length ctx.ir a)) in
      Ir.terminate ctx.ir (Branch (more, body_label, exit_label));
      Ir.place ctx.ir body_label ~depth:ctx.depth;
      let item = Ir.item_load ctx.ir c (Ir.items_address ctx.ir a) i layout in
      ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.scopes } :: ctx.loops;
      (* A Holding name (String_counts) takes a unit for its trip, held by
         the trip's own scope, which a break or a continue releases too. *)
      let is_holding : bool = is_holding_text ctx binding in
      (if is_holding then begin
         let r = own_copy ctx (as_reference (of_register item)) in
         Ir.text_shared ctx.ir r;
         scope_entered ctx;
         held ctx r;
         Hashtbl.replace ctx.locals (Binding.to_int binding) (Reference_local r)
       end
       else Hashtbl.replace ctx.locals (Binding.to_int binding) (local_of_register item));
      statement ctx body;
      if is_holding then scope_left ctx;
      ctx.loops <- List.tl ctx.loops;
      place ctx continue_label;
      ignore (Ir.arithmetic ~into:i ctx.ir Add i (Immediate 1l));
      Ir.terminate ctx.ir (Jump top);
      ctx.depth <- ctx.depth - 1;
      Ir.place ctx.ir exit_label ~depth:ctx.depth
  | Throw _ | Try _ | For_of _ | Function_declaration _ | Declare (Self_name, _) ->
      let form, place = statement_form s in
      refuse form place

(* A loop Loop_spans proves, placed twice (wasm's Lower.loop; Loop_spans
   decides, in one home): the span test (the index at least 0, the limit at
   most each array's length), then the fast copy, each array's items
   address read once before it and its proved accesses with no check; else
   the loop as it was, which traps where it always did. The fast copy meets
   its traps as an inlined copy does (Trap_census' copying mode), so each
   trap's one outcome is the checked copy's. Never inside a fast copy (it
   is innermost). *)
and loop ctx s ~labels ~test_first ~body ~update ~test_after =
  let lays_out item = item_layout item <> None in
  match if Program_facts.Node_table.length ctx.proved_items = 0 then Loop_spans.of_loop ~lays_out ctx.facts s else None with
  | None -> loop_placed ctx ~labels ~test_first ~body ~update ~test_after
  | Some plan ->
      let position = match snd (statement_form s) with Some p -> p | None -> kava_bug "a proved loop with no place" in
      let fast_label = Ir.new_label ctx.ir and checked_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      let tested_next c =
        let next = Ir.new_label ctx.ir in
        Ir.terminate ctx.ir (Branch (c, next, checked_label));
        Ir.place ctx.ir next ~depth:ctx.depth
      in
      tested_next (Ir.compare ctx.ir Greater_or_equal (as_integer ctx (read ctx plan.index position)) (Immediate 0l));
      List.iter
        (fun a ->
          let length = Ir.array_length ctx.ir (as_reference (read ctx a position)) in
          tested_next (Ir.compare ctx.ir Less_or_equal (as_integer ctx (expression ctx plan.limit)) (Register length)))
        plan.arrays;
      place ctx fast_label;
      let items = Long_lists.map (fun a -> (a, Ir.items_address ctx.ir (as_reference (read ctx a position)))) plan.arrays in
      List.iter
        (fun ((access : expression), a) -> Program_facts.Node_table.replace ctx.proved_items access (snd (List.find (fun (b, _) -> Binding.compare a b = 0) items)))
        plan.accesses;
      Trap_census.copy_entered ctx.census;
      loop_placed ctx ~labels ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.census;
      Program_facts.Node_table.reset ctx.proved_items;
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir checked_label ~depth:ctx.depth;
      loop_placed ctx ~labels ~test_first ~body ~update ~test_after;
      place ctx done_label

(* A loop: the test before the body (it leaves when false), the body, the
   continue point, the update, the test after, then back to the top. *)
and loop_placed ctx ~labels ~test_first ~body ~update ~test_after =
  let top = Ir.new_label ctx.ir and continue_label = Ir.new_label ctx.ir and exit_label = Ir.new_label ctx.ir in
  ctx.depth <- ctx.depth + 1;
  place ctx top;
  Option.iter
    (fun test ->
      let c = tested ctx test in
      temporaries_dropped ctx;
      let body_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (c, body_label, exit_label));
      Ir.place ctx.ir body_label ~depth:ctx.depth)
    test_first;
  ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.scopes } :: ctx.loops;
  statement ctx body;
  ctx.loops <- List.tl ctx.loops;
  place ctx continue_label;
  Option.iter (fun u -> effect ctx u; temporaries_dropped ctx) update;
  (match test_after with
   | Some test ->
       let c = tested ctx test in
       temporaries_dropped ctx;
       Ir.terminate ctx.ir (Branch (c, top, exit_label))
   | None -> Ir.terminate ctx.ir (Jump top));
  ctx.depth <- ctx.depth - 1;
  Ir.place ctx.ir exit_label ~depth:ctx.depth

(* A switch on an integer or a string: the discriminant once; each case's test in written order,
   `===` to it, the first that holds jumping to its case; none holding,
   to the default wherever written, or out. Each case runs on into the
   next (fall-through); `break` leaves. *)
and switched ctx discriminant cases =
  let kind =
    match Node_kinds.arm_kind ctx.facts discriminant with
    | Some ((Value_kind.Integer | Value_kind.Text) as k) -> k
    | _ -> refuse "a `switch` on something other than an integer or a string" (expression_place discriminant)
  in
  (* The switch's own scope (a held discriminant: String_counts' Held); the
     discriminant once, in a variable of its kind; a string's case
     compared by its text (===). *)
  scope_entered ctx;
  let matched : expression -> Ir.boolean =
    match kind with
    | Value_kind.Text ->
        let d = Ir.reference_variable ctx.ir in
        Ir.reference_move ctx.ir d (as_reference (expression ctx discriminant));
        fun test -> Ir.texts_equal ctx.ir d (as_reference (expression ctx test))
    | _ ->
        let d = Ir.integer_variable ctx.ir in
        Ir.move ctx.ir d (as_integer ctx (expression ctx discriminant));
        fun test -> Ir.compare ctx.ir Equal d (as_source ctx (expression ctx test))
  in
  temporaries_dropped ctx;
  let exit_label = Ir.new_label ctx.ir in
  let labels = Long_lists.map (fun _ -> Ir.new_label ctx.ir) cases in
  List.iter2
    (fun (case : case) case_label ->
      match case.test with
      | Some test -> (
          match Node_kinds.compared_kinds (Some kind) (Node_kinds.arm_kind ctx.facts test) with
          | Compared k when Value_kind.equal k kind ->
              let c = matched test in
              temporaries_dropped ctx;
              let next = Ir.new_label ctx.ir in
              Ir.terminate ctx.ir (Branch (c, case_label, next));
              Ir.place ctx.ir next ~depth:ctx.depth
          | Never_equal ->
              ignore (expression ctx test);
              temporaries_dropped ctx
          | Compared _ -> refuse "a case of another kind than its discriminant" (expression_place test))
      | None -> ())
    cases labels;
  let default = List.fold_left2 (fun found (case : case) l -> match found, case.test with None, None -> Some l | _ -> found) None cases labels in
  Ir.terminate ctx.ir (Jump (match default with Some l -> l | None -> exit_label));
  ctx.loops <- { exit_label; continue_label = None; labels = []; scope_depth = List.length ctx.scopes } :: ctx.loops;
  (* Each case's declarations are its own (LANGUAGE.md): a scope of its
     own, left as it runs on into the next. *)
  List.iter2
    (fun (case : case) l ->
      place ctx l;
      scope_entered ctx;
      List.iter (statement ctx) case.statements;
      scope_left ctx)
    cases labels;
  ctx.loops <- List.tl ctx.loops;
  place ctx exit_label;
  scope_left ctx

(* A program's parts: each function's graph by its label, in written
   order; the entry's graph (the top-level statements, ending in Exit);
   and the .bss words of the top-level bindings its functions name. *)
type program = { functions : (string * Ir.graph) list; entry : Ir.graph; words : string list }

(* Each top-level declarator's name, by its binding's Binding.to_int: a
   .bss word's label says whose it is. *)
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

(* A top-level function's callee: refused by name when a parameter or its
   result has no class in X2, it binds its parameters by a rest or a
   pattern, or it has no signature. Its result is typing's (Typing_facts.
   result): a Value's class, or none for Void and for Untyped, whose
   `return`s X2 compiles as effects and whose calls' values it refuses. *)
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

(* The Math methods the walk compiles (math and math_number, below). *)
let math_methods = [ "min"; "max"; "floor"; "ceil"; "round"; "trunc"; "abs"; "imul"; "sqrt" ]

(* The global functions the walk compiles by name. *)
let global_functions = [ "String"; "Number"; "toNumber"; "toI32"; "toI64"; "divTrunc"; "divFloor"; "wrapI32" ]

(* Every builtin the walk doesn't compile, refused by name before the walk
   asks any node's kind (wasm's Lower_refusals refuses them first too):
   Node_kinds has no kind for a call typing leaves unproved (Math.sign,
   isNaN, Number.isFinite). Math's methods but the walk's, any other global
   function, and a method of any other global (Number, Object, JSON...)
   but console.log. *)
let unknown_builtins_refused (statements : statement list) =
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee = Member { receiver = Name ("Math", (Global _ | Undeclared), _); key; position = at; _ }; _ })
        when not (List.mem key math_methods) ->
          refuse ("Math." ^ key) (Some at)
      | Tree_nodes.An_expression (Call { callee = Member { receiver = Name (owner, (Global _ | Undeclared), _); key; position = at; _ }; _ })
        when owner <> "Math" && not (owner = "console" && key = "log") ->
          refuse (owner ^ "." ^ key) (Some at)
      | Tree_nodes.An_expression (Call { callee = Name (name, (Global _ | Undeclared), at); _ }) when not (List.mem name global_functions) ->
          refuse ("a call of " ^ name) (Some at)
      | _ -> ())
    statements

let program ~(facts : Program_facts.t) ~(census : Trap_census.census) ~(inlining : Inlining.t) ~(counts : String_counts.t) (statements : statement list) : program =
  let carried = Constant_bindings.carried_table () in
  let functions = Hashtbl.create 16 and globals = Hashtbl.create 16 in
  let declared =
    List.filter_map
      (function
        | Function_declaration { definition; slot = Local { binding; _ } } when Program_facts.Binding_table.mem facts.functions binding ->
            Some (binding, definition)
        | _ -> None)
      statements
  in
  List.iter (fun (binding, definition) -> Hashtbl.replace functions (Binding.to_int binding) (declared_callee facts binding definition)) declared;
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
      counts;
      temporaries = [];
      scopes = [ [] ];
      copy_depth = 0;
      statement_root = None;
    }
  in
  let function_graph (binding, (definition : declared_function)) =
    let f = Hashtbl.find functions (Binding.to_int binding) in
    let ctx = context (Function_body { result = f.result }) ~standalone:(Some binding) in
    Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
    List.iteri
      (fun i c ->
        let local = local_of_register (Ir.parameter ctx.ir c i) in
        Hashtbl.replace ctx.locals (Binding.to_int (Binding.nth definition.base i)) local)
      f.parameters;
    (* A Holding string parameter (String_counts: given an unstable value in
       the body) takes its unit at the entry, its caller's lent one. *)
    List.iteri
      (fun i _ ->
        let binding = Binding.nth definition.base i in
        match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
        | Some (Reference_local r) when is_holding_text ctx binding ->
            Ir.text_shared ctx.ir r;
            held ctx r
        | _ -> ())
      f.parameters;
    List.iter (statement ctx) definition.statements;
    if Ir.is_open ctx.ir then begin
      scopes_released ctx ~depth:0;
      Ir.terminate ctx.ir (Return None)
    end;
    (f.label, Ir.finished ctx.ir)
  in
  let functions_graphs = Long_lists.map function_graph declared in
  let ctx = context Entry ~standalone:None in
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
  List.iter (statement ctx) statements;
  Ir.terminate ctx.ir Exit;
  { functions = functions_graphs; entry = Ir.finished ctx.ir; words }
