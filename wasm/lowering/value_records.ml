(* Which record types are values: value_records.mli says what they are. *)

open Ast
module B = Program_facts.Binding_table
module Nodes = Program_facts.Node_table

let widest = 16

(* Where an expression of a record type sits: the parent form that uses it,
   the allow-list of value_records.mli's rule 3. *)
(* A record's fields list, by its physical identity (typing hands a named
   type's one value to its every use), as Record_layout keys its own. *)
module Fields_memo = Hashtbl.Make (struct
  type t = (string * Kava_types.shape) list
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type place =
  | Bound of Binding.t  (* a declaration's value, or an assignment's to a name *)
  | Argument of Binding.t * int  (* an argument of a program function, by its number *)
  | Returned of Binding.t  (* a `return`'s value, in that function *)
  | Held of Value_kind.t option  (* a place that holds an object (a field of a reference record), its kind *)
  | Held_item of Value_kind.t option  (* an array's item (a store, a push, an array literal's), the items' kind: slots where the array is inline *)
  | Field_of of expression * string  (* a field's value in that record literal *)
  | Receiver  (* the receiver of a field read *)
  | Arm_of of expression  (* an arm of that conditional *)
  | Whole_statement  (* an assignment or a store that is a whole statement: its value unused *)

type t = {
  facts : Program_facts.t option;  (* None: [none] *)
  places : place Nodes.t;
  kinds : Value_kind.t option Nodes.t;
  sets : (string, string list) Hashtbl.t;  (* each field set met: its names, sorted *)
  references : (string, string) Hashtbl.t;  (* a reference set's key: why, its first place *)
  uninlined : (string, string) Hashtbl.t;  (* a set whose arrays hold objects, not slots: why, its first place *)
  arrays_ok : unit Nodes.t;  (* the arrays of records rule 6's allow-list names, by node *)
  flat_forms : bool Nodes.t;
  boxed : unit Nodes.t;
  flat_bindings : bool B.t;  (* is_flat_binding's answers, each found once *)
  keys : string Fields_memo.t;  (* each fields list's set key, found once *)
  noted : unit Fields_memo.t;  (* the fields lists rule 1 has read *)
  lists : (string, (string * Kava_types.shape) list) Hashtbl.t;  (* every fields list of a set, by its key (find_all) *)
  function_bindings : (int, Binding.t) Hashtbl.t;  (* a top-level function's number: its binding *)
  value_fields : bool Fields_memo.t;  (* is_value_kind's, by the fields list's identity *)
}

let empty facts =
  { facts; places = Nodes.create 1; kinds = Nodes.create 1; sets = Hashtbl.create 1; references = Hashtbl.create 1; uninlined = Hashtbl.create 1; arrays_ok = Nodes.create 1;
    flat_forms = Nodes.create 1; boxed = Nodes.create 1; flat_bindings = B.create 1; value_fields = Fields_memo.create 1;
    keys = Fields_memo.create 1; noted = Fields_memo.create 1; lists = Hashtbl.create 1; function_bindings = Hashtbl.create 1 }

let none = empty None

(* A field set's key: Record_layout's, its names sorted, each once. *)
let set_key t fields =
  match Fields_memo.find_opt t.keys fields with
  | Some k -> k
  | None -> let k = Record_layout.key (Record_layout.names_once fields) in Fields_memo.replace t.keys fields k; k

let node_position (e : expression) : Lexer.source_position option =
  match e with
  | Name (_, _, p) | Array_lit (_, p) -> Some p
  | Unary { position; _ } | Binary { position; _ } | Assign { position; _ } | Update { position; _ } | Member { position; _ }
  | Index { position; _ } | Call { position; _ } ->
      Some position
  | _ -> None

type walk = {
  w : t;
  facts_w : Program_facts.t;
  mutable near : Lexer.source_position option;
  mutable met : expression list;  (* every expression of a record type, newest first *)
}

let place_text (p : Lexer.source_position option) = match p with Some p -> Printf.sprintf " (%d:%d)" p.line p.column | None -> ""

(* [key]'s set made a reference set, its first reason kept. *)
let referenced w key why =
  if not (Hashtbl.mem w.w.references key) then Hashtbl.replace w.w.references key (why ^ place_text w.near)

(* A record's fields list met, and every record inside it: rule 1 read
   here, of EVERY fields list, not once a set: two record types of one name
   set (`{ p: number, q: number }` and `{ p: V, q: number }`) share
   Record_layout's set, and either's field can make it a reference. Each
   list is kept beside its set for rules 1's width and 4. *)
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
        | Text | Array_of _ | Map_of _ | Set_of _ | Big | Instance _ | Union _ -> referenced w key (Printf.sprintf "its field %s is no scalar" name))
      fields
  end

let kind_noted w (kind : Value_kind.t option) = match kind with Some (Object fields) -> noted w fields | _ -> ()


(* Only a form that may be a record is placed: a literal of a scalar has no
   place to keep, and Node_table hashes a node with no position by its
   shape, so keeping every `1` would chain them in one bucket. *)
let placed w (e : expression) place =
  match e with
  | Object_lit _ | Name (_, Local _, _) | Member _ | Index _ | Call _ | Conditional _ | Assign _ -> Nodes.replace w.w.places e place
  | _ -> ()

let parameter_kind facts f i =
  match B.find_opt facts.Program_facts.functions f with
  | Some (_, top) -> (match List.nth_opt (Program_facts.parameter_kinds top) i with Some k -> k | None -> None)
  | None -> None

(* [e]'s own kind, asked only of the forms that may be records (a name, a
   field read of a record, an item read, a call of a program function, a
   conditional, a store): Node_kinds answers each of them; a call of a
   builtin or a method is never a record and keeps no shape to ask. *)
let record_candidate facts (e : expression) : Value_kind.t option =
  match e with
  | Name (_, Local _, _) | Index _ | Conditional _ | Assign { target = To_index _ | To_member _; operator = Set; _ } -> Node_kinds.natural facts e
  | Member { receiver; _ } -> (match Node_kinds.natural facts receiver with Some (Value_kind.Object _) -> Node_kinds.natural facts e | _ -> None)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem facts.Program_facts.functions binding -> Program_facts.result_kind facts binding
  | _ -> None

(* [e]'s kind: its own, or a literal's (or a conditional of literals') from
   its place. *)
let rec kind_of_walk (t : t) facts (e : expression) : Value_kind.t option =
  match e with
  | Object_lit _ | Conditional _ -> placed_kind t facts e
  | _ -> record_candidate facts e

(* A literal's or a conditional's kind, from its place where it has none
   of its own, found once. *)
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

(* [e], when an array of a record's, makes that record's arrays hold
   objects, its first reason kept. *)
let array_uninlined w (e : expression) why =
  match Node_kinds.natural w.facts_w e with
  | Some (Value_kind.Array (Kava_types.Record fields)) ->
      let key = set_key w.w fields in
      if not (Hashtbl.mem w.w.uninlined key) then Hashtbl.replace w.w.uninlined key (why ^ place_text w.near)
  | _ -> ()

let item_kind facts receiver =
  match Node_kinds.natural facts receiver with Some (Value_kind.Array item) -> Value_kind.of_shape item | _ -> None

(* The places a node gives its record-typed parts, and rule 2's writes. *)
let expression_parts w (current : Binding.t option) (e : expression) =
  let facts = w.facts_w in
  let receiver_written receiver =
    match Node_kinds.natural facts receiver with
    | Some (Value_kind.Object fields) -> referenced w (set_key w.w fields) "a field written"
    | _ -> ()
  in
  ignore current;
  match e with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ } -> placed w value (Bound binding)
  | Assign { target = To_index { receiver; _ }; operator = Set; value; _ } -> placed w value (Held_item (item_kind facts receiver))
  | Assign { target = To_member (receiver, key); operator; value; _ } ->
      receiver_written receiver;
      if operator = Set then
        placed w value
          (Held (match Node_kinds.natural facts receiver with Some (Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape | _ -> None))
  | Update { target = To_member (receiver, _); _ } -> receiver_written receiver
  | Call { callee = Member { receiver; key = "push" | "unshift"; _ }; arguments = [ Single pushed ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      placed w pushed (Held_item (item_kind facts receiver))
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem facts.functions binding ->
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

(* Rule 6's allow-list, read at the parent: the forms an array of value
   records may take and stay inline. The array as the receiver of an item
   read or an item store, of `push` of one item, of `slice` of two ends,
   of `length`; the iterable of a for-of into a name; and the array moved
   whole (a declaration's value, an assignment's to a name, a program
   function's argument, a `return`'s value, a field's value in a record
   literal or a field store, an item of an array literal, an item store's
   value, a push's argument, an arm). Any other use of one (another
   method, a spread, a walk into a pattern, a builtin's argument, a test)
   makes the set's arrays hold objects (visit). *)
let array_allowed w (e : expression) = Nodes.replace w.w.arrays_ok e ()

let array_uses w (e : expression) =
  match e with
  | Index { receiver; _ } -> array_allowed w receiver
  | Assign { target = To_index { receiver; _ }; value; _ } -> array_allowed w receiver; array_allowed w value
  | Assign { target = To_name _ | To_member _; value; _ } -> array_allowed w value
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single pushed ]; _ } -> array_allowed w receiver; array_allowed w pushed
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ Single _; Single _ ]; _ } -> array_allowed w receiver
  | Member { receiver; key = "length"; _ } -> array_allowed w receiver
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts_w.functions binding ->
      List.iter (function Single x -> array_allowed w x | Spread _ -> ()) arguments
  | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> array_allowed w value | Object_spread _ -> ()) parts
  | Array_lit (items, _) -> List.iter (function Single x -> array_allowed w x | Spread _ -> ()) items
  | Conditional (_, yes, no) -> array_allowed w yes; array_allowed w no
  | _ -> ()

(* The forms whose kind may be an array of records, asked of Node_kinds
   (each one it answers). *)
let array_candidate facts (e : expression) : Value_kind.t option =
  match e with
  | Name (_, Local _, _) | Index _ | Conditional _ | Array_lit _ -> Node_kinds.natural facts e
  | Member { receiver; _ } -> (match Node_kinds.natural facts receiver with Some (Value_kind.Object _) -> Node_kinds.natural facts e | _ -> None)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem facts.Program_facts.functions binding -> Program_facts.result_kind facts binding
  | Call { callee = Member { receiver; key = "slice"; _ }; _ } -> (
      match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> Node_kinds.natural facts e | _ -> None)
  | _ -> None

(* A store, or a call whose answer is dropped, that is a whole statement. *)
let whole_statement w (e : expression) = match e with Assign _ | Call _ -> placed w e Whole_statement | _ -> ()

let statement_parts w (current : Binding.t option) (s : statement) =
  let facts = w.facts_w in
  (match s with
   | For_of { pattern = Leaf (To_name _); iterable; _ } -> array_allowed w iterable
   | Declare (_, declarators) -> List.iter (fun (d : declarator) -> Option.iter (array_allowed w) d.init) declarators
   | Return e -> array_allowed w e
   | _ -> ());
  match s with
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init -> placed w init (Bound binding)
          | _ -> ())
        declarators
  | Expression e -> whole_statement w e
  | For { update = Some e; _ } -> whole_statement w e
  | Return e -> Option.iter (fun f -> placed w e (Returned f)) current
  (* A for-of's name over an array of records takes an item; every name a
     walk of anything else binds (a Map's or a Set's, a key, a value, an
     entry's pattern) or a pattern binds makes its record a reference. *)
  | For_of { pattern; iterable; _ } ->
      let is_array_name : bool =
        match pattern, Node_kinds.natural facts iterable with Leaf (To_name _), Some (Array _) -> true | _ -> false
      in
      List.iter
        (fun (binding, _, _) ->
          let kind = Program_facts.binding_kind facts binding in
          kind_noted w kind;
          match kind with
          | Some (Object fields) when not is_array_name -> referenced w (set_key w.w fields) "a walk of a Map or a Set, or a pattern, names one"
          | _ -> ())
        (Map_forms.pattern_bindings pattern)
  | _ -> ()

let visit w current (node : Tree_nodes.node) =
  match node with
  | Tree_nodes.A_statement s -> statement_parts w current s
  | Tree_nodes.A_pattern _ -> ()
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
      (* A store into an array of records that is no whole statement (its
         value used): the set's arrays hold objects. *)
      (match e with
       | Assign { target = To_index { receiver; _ }; operator = Set; _ } when Nodes.find_opt w.w.places e <> Some Whole_statement ->
           array_uninlined w receiver "a store used as a value"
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
            (* A literal in a place that gives it no type: its set by its keys. *)
            let names = List.filter_map (function Field { key; _ } -> Some key | Object_spread _ -> None) parts in
            referenced w (Record_layout.key names) "a literal in a place the allow-list doesn't name"
        | _ -> ());
      expression_parts w current e

let is_value_set t key : bool = Hashtbl.mem t.sets key && not (Hashtbl.mem t.references key)

(* Asked only once the sets are final: the memo holds answers from then on
   ([finished]). *)
let is_value_kind t (kind : Value_kind.t option) : bool =
  match t.facts, kind with
  | Some _, Some (Object fields) -> (
      match Fields_memo.find_opt t.value_fields fields with
      | Some b -> b
      | None -> let b = is_value_set t (set_key t fields) in Fields_memo.replace t.value_fields fields b; b)
  | _ -> false

let record_kind t e = match t.facts with Some facts -> kind_of_walk t facts e | None -> None

(* Whether an array whose items are [item] holds them inline, as slots:
   a value record's, none of whose arrays met a use rule 6 refuses. *)
let is_inline_item t (item : Kava_types.shape) : bool =
  match item with
  | Record fields -> is_value_kind t (Some (Value_kind.Object fields)) && not (Hashtbl.mem t.uninlined (set_key t fields))
  | _ -> false

let is_inline_kind t (kind : Value_kind.t option) : bool =
  match kind with Some (Value_kind.Object fields) -> is_inline_item t (Kava_types.Record fields) | _ -> false

(* Whether an array of [kind] (an Array) holds its items inline. *)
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
      | Some (_, top) when not (Program_facts.is_comparator facts f) -> i < List.length top.definition.parameters.names && is_flat_binding t (Binding.nth top.definition.base i)
      | _ -> false)

(* Whether the place [e] sits at keeps slots. *)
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
  (* Every function's parameters and result are met, used or not. *)
  B.iter
    (fun binding ((_, top) : int * Program_facts.top_function) ->
      List.iter (kind_noted w) (Program_facts.parameter_kinds top);
      kind_noted w (Program_facts.result_kind facts binding))
    facts.functions;
  B.iter (fun b ((_, f) : int * Program_facts.top_function) -> Hashtbl.replace t.function_bindings f.definition.number b) facts.functions;
  (* Every binding's record, declared and never used too. *)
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
  (* Rule 1's width, then rule 4 to its fixed point, over every fields list
     met (noted kept each, its nested ones too). *)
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
  (* The boxes: a flat form at a place that holds an object, and a value
     record's field read from an object there: copied, so a block a boxed
     value holds is never shared, and its free frees it (Lower's
     slot_released). A dropped answer is no place. *)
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

(* Escapes' answers of wasm's layouts (Escapes.backend_answers, the x86 X3
   design's step 9): this module's record kinds, boxes and flat literals,
   and String_methods' list of the methods whose answer is a fresh string. *)
let escapes_answers values : Escapes.backend_answers =
  {
    record_kind = record_kind values;
    boxed = is_boxed values;
    flat_literal = is_flat_literal values;
    fresh_string_method = (fun key -> Option.is_some (String_methods.routine_of_key key));
  }
