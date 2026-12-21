open Ast

module B = Program_facts.Binding_table

module Nodes = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type mode = Borrowed | Holding

type action = Nothing | Share | Drop_after | Share_drop_after | Held | Share_held

type value = Static | Stable | Local_held | Heap_read | Owned

type place = Take | Use | Argument of string | Hold | Inert | Arm_share

type append_plan = { in_place : bool; old_held : bool }

type t = {
  counting : bool;
  actions : action Nodes.t;
  holding : unit B.t;
  owned_conditionals : unit Nodes.t;
  site_kinds : (int, Value_kind.t) Hashtbl.t;
  drops : (string, bool) Hashtbl.t;
  mutable needs_plans : bool;
  taken : (int, unit) Hashtbl.t;
  slot_borrowed : (int, unit) Hashtbl.t;
  under_risk : unit Nodes.t;
  appends : append_plan Program_facts.Write_table.t;
  counted_names : unit B.t;
  held_reads : unit Program_facts.Write_table.t;
  owned_texts : unit Nodes.t;
}

let none =
  { counting = false; actions = Nodes.create 1; holding = B.create 1; owned_conditionals = Nodes.create 1; site_kinds = Hashtbl.create 1;
    drops = Hashtbl.create 1; needs_plans = false; taken = Hashtbl.create 1; slot_borrowed = Hashtbl.create 1; under_risk = Nodes.create 1;
    appends = Program_facts.Write_table.create 1; held_reads = Program_facts.Write_table.create 1; counted_names = B.create 1; owned_texts = Nodes.create 1 }

let is_slotted ~in_reset_pass ~scalar_replaced ~owned n (site : Escapes.site) : bool =
  match site with
  | { outcome = Local | Passed_down; form; _ } ->
      form <> Escapes.Grown
      && not (in_reset_pass n || scalar_replaced n || Owned_frees.is_owner_held owned n)
  | _ -> false

let is_text_form (form : Escapes.form) : bool =
  match form with
  | Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade -> true
  | Array_literal | Object_literal | Grown | Split | Array_sliced | Collection | Boxed | Collection_grown -> false

let is_block_form (form : Escapes.form) : bool =
  match form with
  | Array_literal | Object_literal | Split | Array_sliced | Collection -> true
  | Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade | Grown | Boxed | Collection_grown -> false

let holds_texts (kind : Value_kind.t) =
  match kind with
  | Array Kava_types.Text -> true
  | Object fields -> List.exists (fun (_, shape) -> shape = Kava_types.Text) fields
  | Map (k, v) -> k = Kava_types.Text || v = Kava_types.Text
  | Set k -> k = Kava_types.Text
  | Number | Integer | Boolean | Text | Array _ -> false

let is_block_kind (kind : Value_kind.t option) : bool =
  match kind with Some (Array _ | Object _ | Map _ | Set _) -> true | _ -> false

type fn = { name : string; is_start : bool; statements : statement list; parameters : Binding.t list }

type source = Value of expression | Appended of write | Fresh_character | Heap_item

type walk = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  answers : Escapes.backend_answers;
  owned : Owned_frees.t;
  in_reset_pass : int -> bool;
  constant_text : expression -> bool;
  sites : Escapes.site array;
  slotted : int -> bool;
  t : t;
  given : (Binding.t * source * string) list ref;
  locals : unit B.t;
  called : (string, string list) Hashtbl.t;
  dropping : (string, unit) Hashtbl.t;
  appends : (fn * write * Binding.t * expression) list ref;
  narrowed_texts : (int, unit) Hashtbl.t;
}

let is_narrowed_text w (e : expression) : bool =
  match Ast_places.expression_place e with Some at -> Hashtbl.mem w.narrowed_texts at.offset | None -> false

let kind w (e : expression) =
  match e with
  | _ when is_narrowed_text w e -> Some Value_kind.Text
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem w.facts.functions binding -> Program_facts.result_kind w.facts binding
  | Call { position; _ }
    when not (Typing_facts.Site_map.mem { operation = Call; position } w.facts.typing.operation_shapes)
         && Global_conversions.called e = None -> None
  | _ -> Node_kinds.natural w.facts e
let is_text w e : bool = kind w e = Some Value_kind.Text
let stored_kind w (wr : write) =
  match wr with
  | Assign { target = To_member (receiver, key); _ } -> (
      match kind w receiver with
      | Some (Value_kind.Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape
      | _ -> Node_kinds.written_kind w.facts wr)
  | Assign { target = To_index { receiver; _ }; _ } -> (
      match kind w receiver with Some (Value_kind.Array item) -> Value_kind.of_shape item | _ -> Node_kinds.written_kind w.facts wr)
  | _ -> Node_kinds.written_kind w.facts wr

let is_text_store w e : bool = stored_kind w e = Some Value_kind.Text

let is_text_binding w binding : bool = Program_facts.binding_kind w.facts binding = Some Value_kind.Text

let is_global w (f : fn) binding : bool =
  B.mem w.facts.top_level binding && ((not f.is_start) || Escapes.is_named_by_a_function w.escapes binding)

let function_name w binding =
  match B.find_opt w.facts.functions binding with Some (_, (f : Program_facts.top_function)) -> Some f.definition.name | None -> None

let drops w name = Option.value ~default:true (Hashtbl.find_opt w.t.drops name)

let is_held_root w receiver : bool = Owned_frees.is_held_place w.owned receiver

let block_kind w (e : expression) =
  match e with Object_lit _ -> w.answers.record_kind e | _ -> kind w e

let elements items = Long_lists.map (function Single x -> x | Spread (x, _) -> x) items

let children (e : expression) : expression list =
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> []
  | Template (_, xs, _) -> xs
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> Long_lists.map (function Field { value; _ } -> value | Object_spread (x, _) -> x) parts
  | Unary { operand; _ } -> [ operand ]
  | Binary { left; right; _ } | Logical (_, left, right) -> [ left; right ]
  | Conditional (a, b, c) -> [ a; b; c ]
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | New (callee, arguments, _) -> callee :: elements arguments
  | Chain x -> [ x ]
  | Instance (_, x) -> [ x ]
  | Instance_of (a, b, _, _) -> [ a; b ]
  | Function _ -> []
  | Written _ -> .

let write_children (wr : write) : expression list =
  match wr with
  | Assign { target; value; _ } -> (
      match target with
      | To_name _ -> [ value ]
      | To_member (r, _) -> [ r; value ]
      | To_index { receiver; key; _ } -> [ receiver; key; value ])
  | Update { target = To_member (r, _); _ } -> [ r ]
  | Update { target = To_index { receiver; key; _ }; _ } -> [ receiver; key ]
  | Update _ -> []
  | Destructure (_, x, _) -> [ x ]

let dropping w (f : fn) = Hashtbl.replace w.dropping f.name ()

let taken w (e : expression) =
  match Escapes.site_at w.escapes e, Escapes.site_index w.escapes e with
  | Some site, Some n when is_text_form site.form -> Hashtbl.replace w.t.taken n ()
  | _ -> ()

let taken_write w (wr : write) =
  match Escapes.write_site_index w.escapes wr with
  | Some n when is_text_form (Escapes.site_of_index w.escapes n).form -> Hashtbl.replace w.t.taken n ()
  | _ -> ()

let is_own_append binding (e : expression) : bool =
  match e with
  | Binary { operator = Add; left = Name (_, Local { binding = b; _ }, _); _ } -> Binding.compare b binding = 0
  | _ -> false

let rec scanned w (f : fn) (e : expression) =
  (match e with
   | Array_lit (items, _) -> List.iter (function Single x -> taken w x | Spread _ -> ()) items
   | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> taken w value | Object_spread _ -> ()) parts
   | Call { callee = Member { key = "push" | "unshift"; _ }; arguments; _ } -> List.iter (function Single x -> taken w x | Spread _ -> ()) arguments
   | _ -> ());
  (match e with
   | Call { callee = Name (_, Local { binding; _ }, _); _ } -> (
       match function_name w binding with Some g -> Hashtbl.replace w.called f.name (g :: Option.value ~default:[] (Hashtbl.find_opt w.called f.name)) | None -> ())
   | Call { callee = Member { key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ } -> (
       match function_name w binding with Some g -> Hashtbl.replace w.called f.name (g :: Option.value ~default:[] (Hashtbl.find_opt w.called f.name)) | None -> ())
   | _ -> ());
  (match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
   | Some (Method { operation = Put | Delete; collection; receiver; _ }) ->
       if holds_texts collection then dropping w f;
       if is_held_root w receiver then dropping w f
   | _ -> ());
  (match Escapes.site_index w.escapes e with
   | Some n when w.slotted n -> (
       let site = w.sites.(n) in
       if is_block_form site.form then
         match site.form, block_kind w e with
         | Collection, _ -> dropping w f
         | _, Some k ->
             if holds_texts k then begin
               dropping w f;
               w.t.needs_plans <- true;
               Hashtbl.replace w.t.site_kinds n k
             end
         | _, None -> dropping w f)
   | _ -> ());
  List.iter (scanned w f) (children e)

let scanned_write w (f : fn) (wr : write) =
  (match wr with
   | Assign { target = To_member _ | To_index _; operator = Set; value; _ } -> taken w value
   | Assign { target = To_member _; operator = Combine _; _ } -> taken_write w wr
   | _ -> ());
  (match wr with
   | Assign { target = To_member (receiver, _) | To_index { receiver; _ }; _ } ->
       if is_text_store w wr then dropping w f;
       if is_held_root w receiver && is_block_kind (stored_kind w wr) then dropping w f
   | Assign { target = To_name (_, Local { binding; _ }, _); _ } when is_global w f binding && is_text_binding w binding -> dropping w f
   | _ -> ());
  List.iter (scanned w f) (write_children wr)

let given w (f : fn) binding source =
  B.replace w.locals binding ();
  w.given := (binding, source, f.name) :: !(w.given)

type part =
  | Run_part of expression
  | Write_part of write
  | Declared of declarator
  | Test of expression
  | Subject of expression
  | Returned of expression
  | Inner of statement

let parts (s : statement) : part list =
  match s with
  | Expression e -> [ Run_part e ]
  | Effect wr -> [ Write_part wr ]
  | Declare (_, declarators) -> Long_lists.map (fun d -> Declared d) declarators
  | If (test, yes, no) -> [ Test test; Inner yes; Inner no ]
  | While { test; body; _ } -> [ Test test; Inner body ]
  | For { init; test; update; body; _ } ->
      Long_lists.append (Inner init :: Option.to_list (Option.map (fun t -> Test t) test))
        (Long_lists.append (Option.to_list (Option.map (fun (u : loop_update) -> Inner (match u with Stepped_by wr -> Effect wr | Evaluated e -> Expression e)) update)) [ Inner body ])
  | For_of { iterable; body; _ } -> [ Subject iterable; Inner body ]
  | Block_statement { statements; _ } -> Long_lists.map (fun s -> Inner s) statements
  | Return e -> [ Returned e ]
  | Switch { discriminant; cases; _ } ->
      Subject discriminant
      :: Long_lists.concat_map (fun (c : case) -> Long_lists.append (Option.to_list (Option.map (fun t -> Test t) c.test)) (Long_lists.map (fun s -> Inner s) c.statements)) cases
  | Labelled (_, s) -> [ Inner s ]
  | Function_declaration _ | Break _ | Continue _ | Empty | Throw _ | Try _ -> []

let rec scanned_statement w (f : fn) (s : statement) =
  let expr = scanned w f in
  (match s with
   | For_of { pattern; iterable; _ } -> (
      let target_given source t =
        match (t : Map_forms.target).slot with
        | Local { binding; _ } when Program_facts.binding_kind w.facts binding = Some Value_kind.Text && not (is_global w f binding) -> given w f binding source
        | _ -> ()
      in
      match Map_forms.walked ~kind_of:(Node_kinds.natural w.facts) iterable with
      | Some _ ->
          Option.iter (target_given Heap_item) (Map_forms.named pattern);
          Option.iter (fun (k, v) -> target_given Heap_item k; target_given Heap_item v) (Map_forms.entry_targets pattern)
      | None ->
          let source = if is_text w iterable then Fresh_character else Heap_item in
          Option.iter (target_given source) (Map_forms.named pattern))
   | _ -> ());
  List.iter
    (fun part ->
      match part with
      | Run_part e -> expr e
      | Write_part wr ->
          (match wr with
           | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value; _ } when is_text_binding w binding ->
               w.appends := (f, wr, binding, value) :: !(w.appends)
           | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = Binary { right; _ } as value; _ }
             when is_text_binding w binding && is_own_append binding value ->
               w.appends := (f, wr, binding, right) :: !(w.appends)
           | _ -> ());
          (match wr with
           | Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ } when is_text_binding w binding && not (is_global w f binding) ->
               given w f binding (match operator with Set -> Value value | Combine _ | Logically _ -> Appended wr)
           | _ -> ());
          scanned_write w f wr
      | Declared d ->
          (match d.pattern, d.init with
           | Leaf (To_name (_, Local { binding; _ }, _)), Some init when Program_facts.binding_kind w.facts binding = Some Value_kind.Text ->
               if Owned_frees.is_owner w.owned binding then dropping w f;
               if not (is_global w f binding) then given w f binding (Value init)
           | Leaf (To_name (_, Local { binding; _ }, _)), _ -> if Owned_frees.is_owner w.owned binding then dropping w f
           | _ -> ());
          Option.iter expr d.init
      | Test e | Subject e | Returned e -> expr e
      | Inner s -> scanned_statement w f s)
    (parts s)

let fresh_site w e =
  match Escapes.site_at w.escapes e, Escapes.site_index w.escapes e with
  | Some site, Some n when is_text_form site.form -> Some n
  | _ -> None

let is_stable_site w n : bool = (w.slotted n && not (Hashtbl.mem w.t.taken n)) || w.in_reset_pass n

let rank = function Static -> 0 | Stable -> 1 | Local_held -> 2 | Heap_read -> 3 | Owned -> 4
let joined a b = if rank a >= rank b then a else b

let rec value_class w (f : fn) (e : expression) : value =
  match e with
  | _ when is_narrowed_text w e -> Owned
  | _ when w.constant_text e -> Static
  | Conditional (_, a, b) -> joined (value_class w f a) (value_class w f b)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem w.facts.functions binding -> Owned
  | Name (_, Local { binding; _ }, _) ->
      if is_global w f binding then Heap_read else if B.mem w.t.holding binding then Local_held else Stable
  | _ -> (
      match fresh_site w e with
      | Some n -> if is_stable_site w n then Stable else Owned
      | None -> Heap_read)

let is_stable w (f : fn) (source : source) : bool =
  match source with
  | Fresh_character -> false
  | Heap_item -> not (drops w f.name)
  | Value e -> (
      match value_class w f e with Static | Stable -> true | Heap_read -> not (drops w f.name) | Local_held | Owned -> false)
  | Appended wr -> (
      match Escapes.write_site_index w.escapes wr with
      | Some n when is_text_form (Escapes.site_of_index w.escapes n).form -> is_stable_site w n
      | _ -> not (drops w f.name))

let rec contains_drop w (f : fn) (e : expression) : bool =
  (match e with
   | Call { callee = Name (_, Local { binding; _ }, _); _ } -> (match function_name w binding with Some g -> drops w g | None -> false)
   | _ -> false)
  || (match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
      | Some (Method { operation = Put | Delete; collection; receiver; _ }) -> holds_texts collection || is_held_root w receiver
      | _ -> false)
  || List.exists (contains_drop w f) (children e)

let write_contains_drop w (f : fn) (wr : write) : bool =
  (match wr with
   | Assign { target = To_member (receiver, _) | To_index { receiver; _ }; _ } ->
       is_text_store w wr || (is_held_root w receiver && is_block_kind (stored_kind w wr))
   | Assign { target = To_name (_, Local { binding; _ }, _); _ } -> is_global w f binding && is_text_binding w binding
   | _ -> false)
  || List.exists (contains_drop w f) (write_children wr)

let recorded w e action = if action <> Nothing then Nodes.replace w.t.actions e action

let action_at w ~(risky : bool) (place : place) (v : value) =
  match place, v with
  | (Take | Arm_share), Owned -> Nothing
  | (Take | Arm_share), Static -> Nothing
  | (Take | Arm_share), _ -> Share
  | Use, Owned -> Drop_after
  | Use, Heap_read when risky -> Share_drop_after
  | Use, _ -> Nothing
  | Argument _, Owned -> Drop_after
  | Argument g, Heap_read when drops w g || risky -> Share_drop_after
  | Argument _, _ -> Nothing
  | Hold, Owned -> Held
  | Hold, Static -> Nothing
  | Hold, (Stable | Local_held | Heap_read) -> Share_held
  | Inert, _ -> Nothing

let rec placed w (f : fn) (place : place) (e : expression) =
  if is_text w e then begin
    let v = value_class w f e in
    if v = Owned then Nodes.replace w.t.owned_texts e ();
    recorded w e (action_at w ~risky:(Nodes.mem w.t.under_risk e) place v);
    match e with
    | Conditional (test, a, b) ->
        placed w f Use test;
        if v = Owned then begin
          Nodes.replace w.t.owned_conditionals e ();
          placed w f Arm_share a;
          placed w f Arm_share b
        end
        else begin
          placed w f Inert a;
          placed w f Inert b
        end
    | _ -> inner w f e
  end
  else inner w f e

and inner w (f : fn) (e : expression) =
  let use = placed w f Use and take = placed w f Take in
  match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
  | Some (Method { receiver; key; value; _ }) -> use receiver; use key; Option.iter use value
  | Some (Size receiver) -> use receiver
  | Some (Iterator (_, receiver)) -> use receiver
  | Some (Unwritten_method _) -> List.iter use (children e)
  | None -> (
      match e with
      | Array_lit (items, _) -> List.iter (function Single x -> take x | Spread (x, _) -> use x) items
      | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> take value | Object_spread (x, _) -> use x) parts
      | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts.functions binding ->
          let g = Option.get (function_name w binding) in
          List.iter (placed w f (Argument g)) (elements arguments)
      | Call { callee = Member { receiver; key = "push" | "unshift"; _ }; arguments; _ } ->
          use receiver;
          List.iter take (elements arguments)
      | Conditional (test, a, b) -> use test; use a; use b
      | _ -> List.iter use (children e))

and bound w (f : fn) binding value =
  if is_global w f binding || B.mem w.t.holding binding then begin
    B.replace w.t.counted_names binding ();
    placed w f Take value
  end
  else placed w f Inert value

and placed_write w (f : fn) (wr : write) =
  let use = placed w f Use and take = placed w f Take in
  match wr with
  | Assign { target = To_member (r, _); operator = Set; value; _ } -> use r; take value
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value; _ } -> use receiver; use key; take value
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ } -> bound w f binding value
  | _ -> List.iter use (write_children wr)

let target_read_held w (f : fn) (wr : write) =
  match wr with
  | Assign { target; operator = Combine _; value; _ } ->
      let counted_place =
        match target with
        | To_member _ -> is_text_store w wr
        | To_name (_, Local { binding; _ }, _) -> is_global w f binding && is_text_binding w binding
        | To_name _ | To_index _ -> false
      in
      if counted_place && contains_drop w f value then Program_facts.Write_table.replace w.t.held_reads wr ()
  | _ -> ()

let rec risk_marked w (f : fn) (s : statement) =
  let marked root =
    if contains_drop w f root then begin
      let rec mark (e : expression) = Nodes.replace w.t.under_risk e (); List.iter mark (children e) in
      mark root
    end
  in
  List.iter
    (fun part ->
      match part with
      | Run_part e -> marked e
      | Write_part wr -> (
          target_read_held w f wr;
          match wr with
          | Assign { target = To_name _; value; _ } -> marked value
          | _ -> if write_contains_drop w f wr then List.iter (fun part -> let rec mark (e : expression) = Nodes.replace w.t.under_risk e (); List.iter mark (children e) in mark part) (write_children wr))
      | Declared d -> Option.iter marked d.init
      | Test e | Subject e | Returned e -> marked e
      | Inner s -> risk_marked w f s)
    (parts s)

let rec placed_statement w (f : fn) ~result_text (s : statement) =
  let use = placed w f Use in
  List.iter
    (fun part ->
      match part with
      | Write_part (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) -> bound w f binding value
      | Write_part (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine _; value; _ }) when is_text_binding w binding -> use value
      | Write_part wr -> placed_write w f wr
      | Run_part e -> use e
      | Declared d -> (
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init -> bound w f binding init
          | _, Some init -> use init
          | _, None -> ())
      | Test e -> use e
      | Subject e -> placed w f (if is_text w e then Hold else Use) e
      | Returned e -> placed w f (if result_text then Take else Use) e
      | Inner s -> placed_statement w f ~result_text s)
    (parts s)

let of_program (read : Kava_program.read) (facts : Program_facts.t) ~escapes ~in_reset_pass ~scalar_replaced ~owned ~answers ~is_constant_text ~keeps_slots : t =
  let t =
    { counting = true; actions = Nodes.create 256; holding = B.create 16; owned_conditionals = Nodes.create 4; site_kinds = Hashtbl.create 16;
      drops = Hashtbl.create 16; needs_plans = false; taken = Hashtbl.create 16; slot_borrowed = Hashtbl.create 16; under_risk = Nodes.create 64;
      appends = Program_facts.Write_table.create 16; held_reads = Program_facts.Write_table.create 16; counted_names = B.create 16; owned_texts = Nodes.create 64 }
  in
  let sites = Array.of_list (Escapes.sites escapes) in
  let slotted_all = Array.mapi (fun n site -> keeps_slots && is_slotted ~in_reset_pass ~scalar_replaced ~owned n site) sites in
  let slotted n = slotted_all.(n) in
  let narrowed_texts = Hashtbl.create 8 in
  List.iter (fun (trap : Trap.t) -> match trap.operation with Narrowed Kava_types.Text -> Hashtbl.replace narrowed_texts trap.position.offset () | _ -> ()) read.program_traps;
  let w =
    { facts; escapes; answers; owned; in_reset_pass; constant_text = is_constant_text; sites; slotted; t; given = ref []; locals = B.create 16; called = Hashtbl.create 16; dropping = Hashtbl.create 16; appends = ref []; narrowed_texts }
  in
  let start = { name = "_start"; is_start = true; statements = read.compilers_tree.statements; parameters = [] } in
  let functions =
    Long_lists.map
      (fun (f : Program_facts.top_function) ->
        ( { name = f.definition.name; is_start = false; statements = f.definition.statements;
            parameters = Long_lists.mapi (fun i _ -> Binding.nth f.definition.base i) f.definition.parameters.names },
          f ))
      facts.function_order
  in
  let all = start :: Long_lists.map fst functions in
  List.iter (fun f -> List.iter (scanned_statement w f) f.statements) all;
  List.iter (fun (f : fn) -> Hashtbl.replace t.drops f.name (Hashtbl.mem w.dropping f.name)) all;
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (f : fn) ->
        if not (Hashtbl.find t.drops f.name) then
          if List.exists (fun g -> Option.value ~default:true (Hashtbl.find_opt t.drops g)) (Option.value ~default:[] (Hashtbl.find_opt w.called f.name)) then begin
            Hashtbl.replace t.drops f.name true;
            changed := true
          end)
      all
  done;
  let by_name = Hashtbl.create 16 in
  List.iter (fun (f : fn) -> Hashtbl.replace by_name f.name f) all;
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (binding, source, name) ->
        if not (B.mem t.holding binding) && not (is_stable w (Hashtbl.find by_name name) source) then begin
          B.replace t.holding binding ();
          changed := true
        end)
      !(w.given)
  done;
  List.iter (fun (f : fn) -> List.iter (risk_marked w f) f.statements) all;
  List.iter
    (fun ((f : fn), (wr : write), binding, (right : expression)) ->
      if is_global w f binding || B.mem t.holding binding then begin
        (match wr with Assign { operator = Set; value; _ } -> taken w value | _ -> taken_write w wr);
        let old_held = Program_facts.Write_table.mem t.held_reads wr || (is_global w f binding && contains_drop w f right) in
        Program_facts.Write_table.replace t.appends wr { in_place = is_text w right && not old_held; old_held }
      end)
    !(w.appends);
  let rec borrowed_sites (e : expression) =
    match e with
    | Conditional (_, a, b) -> borrowed_sites a; borrowed_sites b
    | _ -> Option.iter (fun n -> Hashtbl.replace t.slot_borrowed n ()) (Escapes.site_index escapes e)
  in
  List.iter
    (fun (binding, source, _) ->
      match source with
      | Value e when not (B.mem t.holding binding) -> borrowed_sites e
      | Appended wr when not (B.mem t.holding binding) -> Option.iter (fun n -> Hashtbl.replace t.slot_borrowed n ()) (Escapes.write_site_index escapes wr)
      | _ -> ())
    !(w.given);
  List.iter (fun f -> List.iter (placed_statement w f ~result_text:false) f.statements) [ start ];
  List.iter
    (fun ((f : fn), (top : Program_facts.top_function)) ->
      let result_text = match top.signature with Some { result = Value shape; _ } -> Value_kind.of_shape shape = Some Value_kind.Text | _ -> false in
      List.iter (placed_statement w f ~result_text) f.statements)
    functions;
  t

let is_slotted_site t ~in_reset_pass ~scalar_replaced ~owned n site : bool = is_slotted ~in_reset_pass ~scalar_replaced ~owned n site && not (Hashtbl.mem t.taken n)
let is_taken t n : bool = Hashtbl.mem t.taken n
let append_plan t (wr : write) = if t.counting then Program_facts.Write_table.find_opt t.appends wr else None

let is_target_read_held t (wr : write) : bool = t.counting && Program_facts.Write_table.mem t.held_reads wr

let is_slot_dropping t n : bool = t.counting && not (Hashtbl.mem t.slot_borrowed n)

let counting t = t.counting
let action t e = if t.counting then Option.value ~default:Nothing (Nodes.find_opt t.actions e) else Nothing
let is_holding t binding : bool = t.counting && B.mem t.holding binding
let is_counted_name t binding : bool = t.counting && B.mem t.counted_names binding
let is_owned_text t e : bool = t.counting && Nodes.mem t.owned_texts e
let is_owned_conditional t e : bool = t.counting && Nodes.mem t.owned_conditionals e
let site_kind t n = Hashtbl.find_opt t.site_kinds n
let needs_plans t = t.needs_plans
let drops t name = Option.value ~default:true (Hashtbl.find_opt t.drops name)

let action_text = function
  | Nothing -> "nothing" | Share -> "share" | Drop_after -> "drop after" | Share_drop_after -> "share, drop after"
  | Held -> "held" | Share_held -> "share, held"

