open Ast
module B = Program_facts.Binding_table
module Nodes = Program_facts.Node_table

let widest = 16

module Fields_memo = Hashtbl.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type place =
  | Bound of Binding.t
  | Argument of Binding.t * int
  | Returned of Binding.t
  | Held of Value_kind.t option
  | Held_item of Value_kind.t option
  | Field_of of expression * string
  | Receiver
  | Arm_of of expression
  | Whole_statement

type t = {
  facts : Program_facts.t option;
  places : place Nodes.t;
  kinds : Value_kind.t option Nodes.t;
  sets : (string, string list) Hashtbl.t;
  references : (string, string) Hashtbl.t;
  uninlined : (string, string) Hashtbl.t;
  arrays_ok : unit Nodes.t;
  flat_forms : bool Nodes.t;
  boxed : unit Nodes.t;
  flat_bindings : bool B.t;
  keys : string Fields_memo.t;
  noted : unit Fields_memo.t;
  lists : (string, (string * Kava_types.shape) list) Hashtbl.t;
  function_bindings : (int, Binding.t) Hashtbl.t;
  value_fields : bool Fields_memo.t;
}

let empty facts =
  { facts; places = Nodes.create 1; kinds = Nodes.create 1; sets = Hashtbl.create 1; references = Hashtbl.create 1; uninlined = Hashtbl.create 1; arrays_ok = Nodes.create 1;
    flat_forms = Nodes.create 1; boxed = Nodes.create 1; flat_bindings = B.create 1; value_fields = Fields_memo.create 1;
    keys = Fields_memo.create 1; noted = Fields_memo.create 1; lists = Hashtbl.create 1; function_bindings = Hashtbl.create 1 }

let none = empty None

let set_key t fields =
  match Fields_memo.find_opt t.keys fields with
  | Some k -> k
  | None -> let k = Record_layout.key (Record_layout.names_once fields) in Fields_memo.replace t.keys fields k; k

let node_position (e : expression) : Source_position.t option =
  match e with
  | Name (_, _, p) | Array_lit (_, p) -> Some p
  | Unary { position; _ } | Binary { position; _ } | Member { position; _ }
  | Index { position; _ } | Call { position; _ } ->
      Some position
  | _ -> None

type walk = {
  w : t;
  facts_w : Program_facts.t;
  mutable near : Source_position.t option;
  mutable met : expression list;
}

let place_text (p : Source_position.t option) = match p with Some p -> Printf.sprintf " (%d:%d)" p.line p.column | None -> ""

let referenced w key why =
  if not (Hashtbl.mem w.w.references key) then Hashtbl.replace w.w.references key (why ^ place_text w.near)

let rec noted w (fields : (string * Kava_types.shape) list) =
  if not (Fields_memo.mem w.w.noted fields) then begin
    Fields_memo.replace w.w.noted fields ();
    let key = set_key w.w fields in
    if not (Hashtbl.mem w.w.sets key) then Hashtbl.replace w.w.sets key (List.sort_uniq compare (Record_layout.names_once fields));
    Hashtbl.add w.w.lists key fields;
    List.iter
      (fun (name, (shape : Kava_types.shape)) ->
        match shape with
        | Number | Whole _ | Boolean -> ()
        | Record inner -> noted w inner
        | Text | Array_of _ | Big | Union _ -> referenced w key (Printf.sprintf "its field %s is no scalar" name))
      fields
  end

let kind_noted w (kind : Value_kind.t option) = match kind with Some (Object fields) -> noted w fields | _ -> ()

let placed w (e : expression) place =
  match e with
  | Object_lit _ | Name (_, Local _, _) | Member _ | Index _ | Call _ | Conditional _ -> Nodes.replace w.w.places e place
  | _ -> ()

let parameter_kind facts f i =
  match B.find_opt facts.Program_facts.functions f with
  | Some (_, top) -> (match List.nth_opt (Program_facts.parameter_kinds top) i with Some k -> k | None -> None)
  | None -> None

let record_candidate facts (e : expression) : Value_kind.t option =
  match e with
  | Name (_, Local _, _) | Index _ | Conditional _ -> Node_kinds.natural facts e
  | Member { receiver; _ } -> (match Node_kinds.natural facts receiver with Some (Value_kind.Object _) -> Node_kinds.natural facts e | _ -> None)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem facts.Program_facts.functions binding -> Program_facts.result_kind facts binding
  | _ -> None

let rec kind_of_walk (t : t) facts (e : expression) : Value_kind.t option =
  match e with
  | Object_lit _ | Conditional _ -> placed_kind t facts e
  | _ -> record_candidate facts e

and placed_kind (t : t) facts (e : expression) : Value_kind.t option =
  match Nodes.find_opt t.kinds e with
  | Some k -> k
  | None ->
      let own = record_candidate facts e in
      let k =
        match own with
        | Some _ -> own
        | None -> (
            match e, Nodes.find_opt t.places e with
            | (Object_lit _ | Conditional _), Some place -> (
                match place with
                | Bound b -> Program_facts.binding_kind facts b
                | Argument (f, i) -> parameter_kind facts f i
                | Returned f -> Program_facts.result_kind facts f
                | Held k | Held_item k -> k
                | Field_of (record, key) -> (
                    match kind_of_walk t facts record with
                    | Some (Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape
                    | _ -> None)
                | Arm_of c -> kind_of_walk t facts c
                | Receiver | Whole_statement -> None)
            | _ -> None)
      in
      Nodes.replace t.kinds e k;
      k

let is_record kind : bool = match kind with Some (Value_kind.Object _) -> true | _ -> false

let array_uninlined w (e : expression) why =
  match Node_kinds.natural w.facts_w e with
  | Some (Value_kind.Array (Kava_types.Record fields)) ->
      let key = set_key w.w fields in
      if not (Hashtbl.mem w.w.uninlined key) then Hashtbl.replace w.w.uninlined key (why ^ place_text w.near)
  | _ -> ()

let item_kind facts receiver =
  match Node_kinds.natural facts receiver with Some (Value_kind.Array item) -> Value_kind.of_shape item | _ -> None

let expression_parts w (current : Binding.t option) (e : expression) =
  let facts = w.facts_w in
  ignore current;
  match e with
  | Call { callee = Member { receiver; key = "push" | "unshift"; _ }; arguments = [ (Single pushed | Handed_argument pushed | Inout_argument pushed | Lent_argument { place = pushed; _ }) ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      placed w pushed (Held_item (item_kind facts receiver))
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem facts.functions binding -> let arguments = Ast.argument_elements arguments in
      List.iteri (fun i (a : element) -> match a with Single x -> placed w x (Argument (binding, i)) | Spread _ -> ()) arguments
  | Object_lit (parts, _) -> List.iter (function Field { key; value } -> placed w value (Field_of (e, key)) | Object_spread _ -> ()) parts
  | Array_lit (items, _) ->
      let item = match Node_kinds.natural facts e with Some (Value_kind.Array item) -> Value_kind.of_shape item | _ -> None in
      List.iter
        (function
          | Single x -> placed w x (Held_item item)
          | Spread (operand, _) -> array_uninlined w operand "a spread of one")
        items
  | Member { receiver; _ } -> placed w receiver Receiver
  | Conditional (_, yes, no) -> placed w yes (Arm_of e); placed w no (Arm_of e)
  | _ -> ()

let write_parts w (wr : write) =
  let facts = w.facts_w in
  let receiver_written receiver =
    match Node_kinds.natural facts receiver with
    | Some (Value_kind.Object fields) -> referenced w (set_key w.w fields) "a field written"
    | _ -> ()
  in
  match wr with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = (Plain_value value | Handed_value value); _ } -> placed w value (Bound binding)
  | Assign { target = To_index { receiver; _ }; operator = Set; value = (Plain_value value | Handed_value value); _ } -> placed w value (Held_item (item_kind facts receiver))
  | Assign { target = To_member (receiver, key); operator; value = (Plain_value value | Handed_value value); _ } ->
      receiver_written receiver;
      if operator = Set then
        placed w value
          (Held (match Node_kinds.natural facts receiver with Some (Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape | _ -> None))
  | Update { target = To_member (receiver, _); _ } -> receiver_written receiver
  | _ -> ()

let array_allowed w (e : expression) = Nodes.replace w.w.arrays_ok e ()

let write_array_uses w (wr : write) =
  match wr with
  | Assign { target = To_index { receiver; _ }; value = (Plain_value value | Handed_value value); _ } -> array_allowed w receiver; array_allowed w value
  | Assign { target = To_name _ | To_member _; value = (Plain_value value | Handed_value value); _ } -> array_allowed w value
  | _ -> ()

let array_uses w (e : expression) =
  match e with
  | Index { receiver; _ } -> array_allowed w receiver
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ (Single pushed | Handed_argument pushed | Inout_argument pushed | Lent_argument { place = pushed; _ }) ]; _ } -> array_allowed w receiver; array_allowed w pushed
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ (Single _ | Handed_argument _ | Inout_argument _ | Lent_argument { place = _; _ }); (Single _ | Handed_argument _ | Inout_argument _ | Lent_argument { place = _; _ }) ]; _ } -> array_allowed w receiver
  | Member { receiver; key = "length"; _ } -> array_allowed w receiver
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts_w.functions binding -> let arguments = Ast.argument_elements arguments in
      List.iter (function Single x -> array_allowed w x | Spread _ -> ()) arguments
  | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> array_allowed w value | Object_spread _ -> ()) parts
  | Array_lit (items, _) -> List.iter (function Single x -> array_allowed w x | Spread _ -> ()) items
  | Conditional (_, yes, no) -> array_allowed w yes; array_allowed w no
  | _ -> ()

let array_candidate facts (e : expression) : Value_kind.t option =
  match e with
  | Name (_, Local _, _) | Index _ | Conditional _ | Array_lit _ -> Node_kinds.natural facts e
  | Member { receiver; _ } -> (match Node_kinds.natural facts receiver with Some (Value_kind.Object _) -> Node_kinds.natural facts e | _ -> None)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem facts.Program_facts.functions binding -> Program_facts.result_kind facts binding
  | Call { callee = Member { receiver; key = "slice"; _ }; _ } -> (
      match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> Node_kinds.natural facts e | _ -> None)
  | _ -> None

let whole_statement w (e : expression) = match e with Call _ -> placed w e Whole_statement | _ -> ()

let statement_parts w (current : Binding.t option) (s : statement) =
  let facts = w.facts_w in
  (match s with
   | For_of { pattern = Leaf (To_name _); iterable; _ } -> array_allowed w iterable
   | (Declare _ | Declare_owned _) as declaring -> List.iter (fun (d : declarator) -> Option.iter (array_allowed w) (Option.map Ast.value_expression d.init)) (Ast.declarators declaring)
   | Return e -> array_allowed w e
   | _ -> ());
  match s with
  | (Declare _ | Declare_owned _) as declaring ->
      let declarators = Ast.declarators declaring in
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some (Plain_value init | Handed_value init) -> placed w init (Bound binding)
          | _ -> ())
        declarators
  | Expression e -> whole_statement w e
  | For { update = Some (Evaluated e); _ } -> whole_statement w e
  | Return e -> Option.iter (fun f -> placed w e (Returned f)) current
  | For_of { pattern; _ } ->
      Option.iter (fun (binding, _, _) -> kind_noted w (Program_facts.binding_kind facts binding)) (Program_facts.named_binding pattern)
  | _ -> ()

let visit w current (node : Tree_nodes.node) =
  match node with
  | Tree_nodes.A_statement s -> statement_parts w current s
  | Tree_nodes.A_pattern _ -> ()
  | Tree_nodes.A_write wr ->
      w.near <- Some (Ast_places.write_place wr);
      write_array_uses w wr;
      let kind = Node_kinds.written_kind w.facts_w wr in
      if is_record kind then kind_noted w kind;
      write_parts w wr
  | Tree_nodes.An_expression e ->
      (match node_position e with Some p -> w.near <- Some p | None -> ());
      array_uses w e;
      (match array_candidate w.facts_w e with
       | Some (Value_kind.Array (Kava_types.Record _)) ->
           if not (Nodes.mem w.w.arrays_ok e) then array_uninlined w e "a use of its array rule 6 doesn't name";
           (match e with
            | Array_lit (items, _) when List.exists (function Spread _ -> true | Single _ -> false) items -> array_uninlined w e "a literal with a spread"
            | _ -> ())
       | _ -> ());
      let kind = kind_of_walk w.w w.facts_w e in
      if is_record kind then begin
        kind_noted w kind;
        w.met <- e :: w.met;
        if not (Nodes.mem w.w.places e) then
          match kind with
          | Some (Object fields) -> referenced w (set_key w.w fields) "a use the allow-list doesn't name"
          | _ -> ()
      end
      else (
        match e with
        | Object_lit (parts, _) when not (Nodes.mem w.w.places e) ->
            let names = List.filter_map (function Field { key; _ } -> Some key | Object_spread _ -> None) parts in
            referenced w (Record_layout.key names) "a literal in a place the allow-list doesn't name"
        | _ -> ());
      expression_parts w current e

let is_value_set t key : bool = Hashtbl.mem t.sets key && not (Hashtbl.mem t.references key)

let is_value_kind t (kind : Value_kind.t option) : bool =
  match t.facts, kind with
  | Some _, Some (Object fields) -> (
      match Fields_memo.find_opt t.value_fields fields with
      | Some b -> b
      | None -> let b = is_value_set t (set_key t fields) in Fields_memo.replace t.value_fields fields b; b)
  | _ -> false

let record_kind t e = match t.facts with Some facts -> kind_of_walk t facts e | None -> None

let is_inline_item t (item : Kava_types.shape) : bool =
  match item with
  | Record fields -> is_value_kind t (Some (Value_kind.Object fields)) && not (Hashtbl.mem t.uninlined (set_key t fields))
  | _ -> false

let is_inline_kind t (kind : Value_kind.t option) : bool =
  match kind with Some (Value_kind.Object fields) -> is_inline_item t (Kava_types.Record fields) | _ -> false

let is_inline_array t (kind : Value_kind.t option) : bool =
  match kind with Some (Value_kind.Array item) -> is_inline_item t item | _ -> false

let is_flat_binding t binding : bool =
  match t.facts with
  | None -> false
  | Some facts -> (
      match B.find_opt t.flat_bindings binding with
      | Some b -> b
      | None ->
          let b =
            (not (B.mem facts.top_level binding))
            && (not (B.mem facts.comparator_parameters binding))
            && is_value_kind t (Program_facts.binding_kind facts binding)
          in
          B.replace t.flat_bindings binding b;
          b)

let is_flat_result t f : bool =
  match t.facts with
  | None -> false
  | Some facts -> (not (Program_facts.is_comparator facts f)) && is_value_kind t (Program_facts.result_kind facts f)

let answers_slots t (top : Program_facts.top_function) =
  match t.facts with
  | None -> false
  | Some facts -> (
      ignore facts;
      match Hashtbl.find_opt t.function_bindings top.definition.number with
      | Some b -> is_flat_result t b
      | None -> false)

let flat_parameter t f i =
  match t.facts with
  | None -> false
  | Some facts -> (
      match B.find_opt facts.functions f with
      | Some (_, top) when not (Program_facts.is_comparator facts f) -> i < List.length (Ast.parameter_bindings top.definition.parameters) && is_flat_binding t (Binding.nth top.definition.base i)
      | _ -> false)

let rec flat_place t (e : expression) =
  match Nodes.find_opt t.places e with
  | Some (Bound b) -> is_flat_binding t b
  | Some (Argument (f, i)) -> flat_parameter t f i
  | Some (Returned f) -> is_flat_result t f
  | Some (Held_item k) -> is_inline_kind t k
  | Some (Held _) | Some Whole_statement | None -> false
  | Some (Field_of (record, _)) -> (match record with Object_lit _ -> is_value_kind t (record_kind t record) && flat_place t record | _ -> false)
  | Some (Arm_of c) -> flat_place t c
  | Some Receiver -> true

let rec flat_form t (e : expression) =
  match Nodes.find_opt t.flat_forms e with
  | Some b -> b
  | None ->
      let b =
        is_value_kind t (record_kind t e)
        &&
        match e with
        | Object_lit _ | Conditional _ -> flat_place t e
        | Name (_, Local { binding; _ }, _) -> is_flat_binding t binding
        | Call { callee = Name (_, Local { binding; _ }, _); _ } -> is_flat_result t binding
        | Member { receiver; _ } -> flat_form t receiver
        | Index { receiver; _ } -> (match t.facts with Some facts -> is_inline_array t (Node_kinds.natural facts receiver) | None -> false)
        | _ -> false
      in
      Nodes.replace t.flat_forms e b;
      b

let rec of_program (read : Kava_program.read) (facts : Program_facts.t) : t =
  if Program_facts.is_exported facts then none else of_walked read facts

and of_walked (read : Kava_program.read) (facts : Program_facts.t) : t =
  let t = empty (Some facts) in
  let w = { w = t; facts_w = facts; near = None; met = [] } in
  B.iter
    (fun binding ((_, top) : int * Program_facts.top_function) ->
      List.iter (kind_noted w) (Program_facts.parameter_kinds top);
      kind_noted w (Program_facts.result_kind facts binding))
    facts.functions;
  B.iter (fun b ((_, f) : int * Program_facts.top_function) -> Hashtbl.replace t.function_bindings f.definition.number b) facts.functions;
  B.iter (fun binding _ -> kind_noted w (Program_facts.binding_kind facts binding)) facts.declarations;
  List.iter
    (fun (top : Program_facts.top_function) ->
      let binding = Hashtbl.find_opt t.function_bindings top.definition.number in
      w.near <- Some top.definition.position;
      Tree_nodes.iter (visit w binding) top.definition.statements)
    facts.function_order;
  w.near <- None;
  let start = List.filter (function Function_declaration _ -> false | _ -> true) read.compilers_tree.statements in
  Tree_nodes.iter (visit w None) start;
  let set_fields = t.lists in
  let changed = ref true in
  while !changed do
    changed := false;
    Hashtbl.iter
      (fun key fields ->
        if is_value_set t key then
          List.iter
            (fun (name, (shape : Kava_types.shape)) ->
              match shape with
              | Record inner when not (is_value_set t (set_key t inner)) ->
                  w.near <- None;
                  referenced w key (Printf.sprintf "its field %s is a reference record" name);
                  changed := true
              | _ -> ())
            fields)
      set_fields
  done;
  Hashtbl.iter
    (fun key fields ->
      if is_value_set t key then
        let n = if List.length fields > widest then List.length fields else Inline_layout.width facts.records fields in
        if n > widest then (w.near <- None; referenced w key (Printf.sprintf "%d slots, past %d" n widest)))
    set_fields;
  List.iter
    (fun e ->
      if is_value_kind t (record_kind t e) && not (flat_place t e) && Nodes.find_opt t.places e <> Some Whole_statement then
        match e with
        | Object_lit _ | Conditional _ -> ()
        | Member _ -> Nodes.replace t.boxed e ()
        | _ -> if flat_form t e then Nodes.replace t.boxed e ())
    w.met;
  t

let is_flat_form t e : bool = match t.facts with None -> false | Some _ -> flat_form t e && (match e with Object_lit _ | Conditional _ -> true | _ -> flat_place t e)
let is_boxed t e : bool = Nodes.mem t.boxed e

let boxed_values t = Nodes.fold (fun e () acc -> match record_kind t e with Some k -> (e, k) :: acc | None -> acc) t.boxed []
let is_flat_literal t e : bool = match e with Object_lit _ -> is_flat_form t e | _ -> false

let dump t =
  let lines =
    Hashtbl.fold
      (fun key names lines ->
        let verdict =
          match Hashtbl.find_opt t.references key with
          | Some why -> "reference: " ^ why
          | None -> (
              match Hashtbl.find_opt t.uninlined key with
              | Some why -> "value; its arrays hold objects: " ^ why
              | None -> "value")
        in
        Printf.sprintf "{%s} -> %s" (String.concat ", " names) verdict :: lines)
      t.sets []
  in
  String.concat "" (Long_lists.map (fun l -> l ^ "\n") (List.sort compare lines))

let escapes_answers values : Escapes.backend_answers =
  {
    record_kind = record_kind values;
    boxed = is_boxed values;
    flat_literal = is_flat_literal values;
    fresh_string_method =
      (fun key ->
        Option.is_some (String_methods.routine_of_key key) || key = "[]"
        || match Builtin_table.text_method_named key with Some (Char_at | At) -> true | _ -> false);
  }
