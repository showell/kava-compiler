open Ast

type form = Array_literal | Object_literal | Text_joined | Text_appended | Templated | Sliced | Joined | Grown | Stringified | Remade | Split | Array_sliced | Collection | Boxed | Collection_grown

type reason =
  | Returned
  | Into_global
  | Into_page_array
  | Into_heap
  | Unknown_call

type outcome = Local | Passed_down | Escapes of reason list

type site = {
  form : form;
  owner : string;
  position : Lexer.source_position option;
  near : Lexer.source_position option;
  keys : string list;
  outcome : outcome;
}

let form_text = function
  | Array_literal -> "array literal"
  | Object_literal -> "object literal"
  | Text_joined -> "string +"
  | Text_appended -> "string +="
  | Templated -> "template"
  | Sliced -> "slice"
  | Joined -> "join"
  | Grown -> "push growth"
  | Stringified -> "String(n)"
  | Remade -> "string method"
  | Split -> "split"
  | Array_sliced -> "array slice"
  | Collection -> "Map or Set"
  | Collection_grown -> "Map or Set growth"
  | Boxed -> "boxed value"

let reason_text = function
  | Returned -> "returned"
  | Into_global -> "into a global"
  | Into_page_array -> "into an array the page passed"
  | Into_heap -> "into the heap"
  | Unknown_call -> "an unknown call"

let kava_fault what = invalid_arg ("Escapes: kava's fault: " ^ what)
let refused_form ?at what = Facts_refusal.refuse ?at what

let flag_top = 1
let flag_unknown = 2
let flag_under_global = 4
let flag_global_read = 8
let flag_page_passed = 16

module Ints = struct
  type t = { mutable items : int array; mutable length : int }

  let create () = { items = Array.make 64 0; length = 0 }

  let push g x =
    if g.length = Array.length g.items then begin
      let bigger = Array.make (2 * g.length) 0 in
      Array.blit g.items 0 bigger 0 g.length;
      g.items <- bigger
    end;
    g.items.(g.length) <- x;
    g.length <- g.length + 1
end

module Physical = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let form_number = function
  | Array_literal -> 0 | Object_literal -> 1 | Text_joined -> 2 | Text_appended -> 3
  | Templated -> 4 | Sliced -> 5 | Joined -> 6 | Grown -> 7 | Stringified -> 8 | Remade -> 9 | Split -> 10 | Array_sliced -> 11 | Collection -> 12 | Boxed -> 13 | Collection_grown -> 14

type made = {
  made_form : form;
  made_unit : int;
  made_position : Lexer.source_position option;
  made_near : Lexer.source_position option;
  made_keys : string list;
  made_node : int;
}

type unit_facts = {
  name : string;
  parameter_nodes : int option array;
  return_node : int;
  mutable passed : int list;
  callees : (int, unit) Hashtbl.t;
  mutable callee_order : int list;
}

type use = Use_returned | Use_stored | Use_bound | Use_argument | Use_printed

type mutation = { container : int; field : string; receiver : expression; is_global_stored : bool }

type backend_answers = {
  record_kind : expression -> Value_kind.t option;
  boxed : expression -> bool;
  flat_literal : expression -> bool;
  fresh_string_method : string -> bool;
}

type state = {
  facts : Program_facts.t;
  answers : backend_answers;
  parent : Ints.t;
  size : Ints.t;
  flags : Ints.t;
  mutable fields : (string * int) list array;
  field_index : (int * string, int) Hashtbl.t;
  field_count : Ints.t;
  mutable units : unit_facts array;
  function_units : int Program_facts.Binding_table.t;
  bindings : (int, int * Binding.t) Hashtbl.t;
  mutable made : made list;
  mutable made_count : int;
  positioned : (int * int, int) Hashtbl.t;
  objects : int Physical.t;
  boxes : int Physical.t;
  mutable near : Lexer.source_position option;
  lent : unit Program_facts.Binding_table.t;
  owned : unit Program_facts.Binding_table.t;
  handovers : (int * int, Ownership_facts.handover) Hashtbl.t;
  met : (int * int, unit) Hashtbl.t;
  mutable iterations : (Lexer.source_position * int) list;
  mutable mutations : mutation list;
  local_inits : expression Program_facts.Binding_table.t;
  reassigned : unit Program_facts.Binding_table.t;
  mutable returns : (int * expression) list;
  mutable arguments_given : (int * int * expression) list;
  mutable item_stores : (write * expression) list;
  mutable growths : (int * expression) list;
  is_frames : bool;
}

let fresh st flags =
  let n = st.parent.length in
  Ints.push st.parent n;
  Ints.push st.size 1;
  Ints.push st.flags flags;
  Ints.push st.field_count 0;
  if n >= Array.length st.fields then begin
    let bigger = Array.make (2 * n + 64) [] in
    Array.blit st.fields 0 bigger 0 (Array.length st.fields);
    st.fields <- bigger
  end;
  n

let rec find st n =
  let p = st.parent.items.(n) in
  if p = n then n
  else begin
    let grand = st.parent.items.(p) in
    st.parent.items.(n) <- grand;
    find st grand
  end

let union st a b =
  let pending = ref [ (a, b) ] in
  while !pending <> [] do
    match !pending with
    | [] -> ()
    | (a, b) :: rest ->
        pending := rest;
        let ra = find st a and rb = find st b in
        if ra <> rb then begin
          let weight r = st.size.items.(r) + st.field_count.items.(r) in
          let big, small = if weight ra >= weight rb then ra, rb else rb, ra in
          st.parent.items.(small) <- big;
          st.size.items.(big) <- st.size.items.(big) + st.size.items.(small);
          st.flags.items.(big) <- st.flags.items.(big) lor st.flags.items.(small);
          List.iter
            (fun (key, c) ->
              match Hashtbl.find_opt st.field_index (big, key) with
              | Some held -> pending := (held, c) :: !pending
              | None ->
                  st.fields.(big) <- (key, c) :: st.fields.(big);
                  st.field_count.items.(big) <- st.field_count.items.(big) + 1;
                  Hashtbl.replace st.field_index (big, key) c)
            st.fields.(small);
          st.fields.(small) <- []
        end
  done

let contents_class st n ~key =
  let r = find st n in
  match Hashtbl.find_opt st.field_index (r, key) with
  | Some c -> find st c
  | None ->
      let c = fresh st 0 in
      st.fields.(r) <- (key, c) :: st.fields.(r);
      st.field_count.items.(r) <- st.field_count.items.(r) + 1;
      Hashtbl.replace st.field_index (r, key) c;
      c

let mark st n flag =
  let r = find st n in
  st.flags.items.(r) <- st.flags.items.(r) lor flag

let joined st a b = match a, b with Some x, Some y -> union st x y; a | Some _, None -> a | None, _ -> b

let is_heap (kind : Value_kind.t option) : bool =
  match kind with
  | Some (Text | Array _ | Object _ | Map _ | Set _) -> true
  | Some (Number | Integer | Boolean) | None -> false

let key_field = "[key]"

let operation_kind (facts : Program_facts.t) operation position =
  match Typing_facts.Site_map.find_opt { operation; position } facts.typing.operation_shapes with
  | Some shape -> Value_kind.of_shape shape
  | None -> None

let rec is_heap_value (facts : Program_facts.t) (e : expression) : bool =
  match e with
  | Binary { operator = Add; position; _ } -> operation_kind facts Typing_facts.Binary_operation position = Some Value_kind.Text
  | Binary _ | Unary _ | Number _ | Boolean _ | Null | Undefined -> false
  | Conditional (_, yes, no) | Logical (_, yes, no) -> is_heap_value facts yes || is_heap_value facts no
  | _ -> is_heap (Node_kinds.natural facts e)

let agrees (into : Ownership_facts.into) ~(is_known : bool) use : bool =
  match into, use with
  | Returned, Use_returned | Stored, Use_stored | Bound _, Use_bound | Printed, Use_printed -> true
  | Own_argument { callee = Some _; _ }, Use_argument -> is_known
  | Own_argument { callee = None; _ }, Use_argument -> not is_known
  | (Returned | Stored | Bound _ | Printed | Own_argument _ | Thrown | Unpacked | Captured), _ -> false

let use_text = function
  | Use_returned -> "returned" | Use_stored -> "stored" | Use_bound -> "bound"
  | Use_argument -> "passed" | Use_printed -> "printed"

let direct st (e : expression) use ~(is_known : bool) ~(is_top_target : bool) =
  match e with
  | Name (name, Local { binding; _ }, position) ->
      if Program_facts.Binding_table.mem st.lent binding then begin
        match use with
        | Use_returned | Use_stored -> kava_fault (Printf.sprintf "the lent `%s` %s (line %d)" name (use_text use) position.line)
        | Use_bound when is_top_target -> kava_fault (Printf.sprintf "the lent `%s` written to a top-level binding (line %d)" name position.line)
        | Use_bound | Use_argument | Use_printed -> ()
      end
      else if Program_facts.Binding_table.mem st.owned binding then begin
        let key = (Binding.to_int binding, position.offset) in
        match Hashtbl.find_opt st.handovers key with
        | Some h ->
            if not (agrees h.into ~is_known use) then
              kava_fault (Printf.sprintf "the owned `%s` %s where kava's handover says otherwise (line %d)" name (use_text use) position.line);
            Hashtbl.replace st.met key ()
        | None -> (
            match use with
            | Use_returned | Use_stored -> kava_fault (Printf.sprintf "the owned `%s` %s with no handover (line %d)" name (use_text use) position.line)
            | Use_bound | Use_argument | Use_printed -> ())
      end
  | _ -> ()

let plain st e use = direct st e use ~is_known:true ~is_top_target:false

let reassigned_noted st binding = Program_facts.Binding_table.replace st.reassigned binding ()

let binding_node st _u binding =
  if not (is_heap (Program_facts.binding_kind st.facts binding)) then None
  else begin
    let key = Binding.to_int binding in
    match Hashtbl.find_opt st.bindings key with
    | Some (n, _) -> Some n
    | None ->
        let n = fresh st 0 in
        Hashtbl.replace st.bindings key (n, binding);
        Some n
  end

let site st u form ~position (e : expression) ~keys =
  let n = fresh st 0 in
  let number = st.made_count in
  st.made <- { made_form = form; made_unit = u; made_position = position; made_near = st.near; made_keys = keys; made_node = n } :: st.made;
  st.made_count <- number + 1;
  (match position with
   | Some (p : Lexer.source_position) -> Hashtbl.replace st.positioned (form_number form, p.offset) number
   | None -> Physical.replace st.objects e number);
  n

let written_site st u form (p : Lexer.source_position) ~keys =
  let n = fresh st 0 in
  let number = st.made_count in
  st.made <- { made_form = form; made_unit = u; made_position = Some p; made_near = st.near; made_keys = keys; made_node = n } :: st.made;
  st.made_count <- number + 1;
  Hashtbl.replace st.positioned (form_number form, p.offset) number;
  n

let boxed_site st u (e : expression) =
  let n = fresh st 0 in
  let number = st.made_count in
  let keys = match st.answers.record_kind e with Some (Value_kind.Object fields) -> Record_layout.names_once fields | _ -> [] in
  st.made <- { made_form = Boxed; made_unit = u; made_position = None; made_near = st.near; made_keys = keys; made_node = n } :: st.made;
  st.made_count <- number + 1;
  Physical.replace st.boxes e number;
  n

let stored st value container ~key = union st value (contents_class st container ~key)

let mutated st value container ~key ~(receiver : expression) ~(stored_value : expression option) =
  stored st value container ~key;
  let is_global_stored : bool =
    match stored_value with Some (Name (_, Local { binding; _ }, _)) -> Program_facts.Binding_table.mem st.facts.top_level binding | _ -> false
  in
  st.mutations <- { container; field = key; receiver; is_global_stored } :: st.mutations

let receiver_written st u (e : expression) ~(receiver : expression) ~(r : int option) ~position ~(growth_site : form option) (w : Receiver_writes.write) =
  match w.grows, growth_site, r with
  | Always, Some form, Some r ->
      let grown = site st u form ~position e ~keys:[] in
      st.growths <- (grown, receiver) :: st.growths;
      union st r grown
  | At_the_length, _, _ -> kava_fault "a method that grows an array at its length, which only an item store does"
  | (Always | Never), _, _ -> ()

let array_method_write key : Receiver_writes.write =
  match Receiver_writes.of_method key with
  | Some w -> w
  | None -> kava_fault (Printf.sprintf "the array method `%s`, which Receiver_writes has no answer for" key)

let elements_walked arguments ~each =
  List.iteri
    (fun number argument ->
      match argument with
      | Single a -> each number a
      | Spread (_, p) -> refused_form ~at:p "a spread")
    arguments

let rec value st u (e : expression) : int option =
  if st.answers.boxed e then begin
    ignore (unboxed_value st u e);
    Some (boxed_site st u e)
  end
  else unboxed_value st u e

and unboxed_value st u (e : expression) : int option =
  match Map_forms.form ~kind_of:(Node_kinds.natural st.facts) e with
  | Some (Method c) -> collection_method st u e c
  | Some (Size _ | Iterator _ | Unwritten_method _) | None -> plain_value st u e

and collection_method st u (e : expression) (c : Map_forms.call) =
  st.near <- Some c.position;
  let r = value st u c.receiver in
  let walked field x =
    (match value st u x, r, field with Some v, Some r, Some field -> mutated st v r ~key:field ~receiver:c.receiver ~stored_value:(Some x) | _ -> ());
    direct st x Use_argument ~is_known:false ~is_top_target:false
  in
  let write =
    match Receiver_writes.of_method (Map_forms.operation_name c.operation) with
    | Some w -> w
    | None -> kava_fault (Printf.sprintf "the collection method `%s`, which Receiver_writes has no answer for" (Map_forms.operation_name c.operation))
  in
  let is_kept : bool = write.stores_arguments in
  walked (if is_kept then Some key_field else None) c.key;
  Option.iter (walked (Some "")) c.value;
  receiver_written st u e ~receiver:c.receiver ~r ~position:(Some c.position) ~growth_site:(if st.is_frames then Some Collection_grown else None) write;
  match c.operation, r with
  | Get, Some r when is_heap_value st.facts e -> Some (contents_class st r ~key:"")
  | (Put | Add), _ -> r
  | (Get | Has | Delete), _ -> None

and plain_value st u (e : expression) : int option =
  let facts = st.facts in
  match e with
  | Number _ | Boolean _ | Text _ | Null | Undefined -> None
  | Name (_, Local { binding; _ }, _) -> binding_node st u binding
  | Name (_, (Global _ | Unresolved | Undeclared), _) -> None
  | Template (_, [], _) -> None
  | Template (_, expressions, positions) ->
      List.iter (fun x -> ignore (value st u x)) expressions;
      let position = match positions with p :: _ -> Some p | [] -> None in
      Some (site st u Templated ~position e ~keys:[])
  | Unary { operand; _ } -> ignore (value st u operand); None
  | Binary { operator = Add; left; right; position; _ } when is_heap_value facts e ->
      ignore (value st u left);
      ignore (value st u right);
      Some (site st u Text_joined ~position:(Some position) e ~keys:[])
  | Binary { left; right; _ } -> ignore (value st u left); ignore (value st u right); None
  | Logical (_, left, right) ->
      let a = value st u left in
      let b = value st u right in
      if is_heap_value facts e then joined st a b else None
  | Conditional (test, yes, no) ->
      ignore (value st u test);
      let a = value st u yes in
      let b = value st u no in
      joined st a b
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> Some (fresh st flag_top)
  | Member { receiver = Name ("Math", Global _, _); _ } -> None
  | Member { receiver; key = "length"; _ } when not (is_heap_value facts e) -> ignore (value st u receiver); None
  | Member { receiver; key; _ } -> (
      let r = value st u receiver in
      match r with Some r when is_heap_value facts e -> Some (contents_class st r ~key) | _ -> None)
  | Index { receiver; key; position; _ } when st.answers.fresh_string_method "[]" && Node_kinds.natural facts receiver = Some Value_kind.Text ->
      ignore (value st u receiver);
      ignore (value st u key);
      Some (site st u Remade ~position:(Some position) e ~keys:[])
  | Index { receiver; key; _ } -> (
      let r = value st u receiver in
      ignore (value st u key);
      match r with Some r when is_heap_value facts e -> Some (contents_class st r ~key:"") | _ -> None)
  | Array_lit (items, position) ->
      let n = site st u Array_literal ~position:(Some position) e ~keys:[] in
      List.iter
        (function
          | Single item ->
              Option.iter (fun v -> stored st v n ~key:"") (value st u item);
              plain st item Use_stored
          | Spread (operand, _) ->
              Option.iter (fun v -> union st (contents_class st v ~key:"") (contents_class st n ~key:"")) (value st u operand))
        items;
      Some n
  | Object_lit (parts, _) when st.answers.flat_literal e ->
      List.iter
        (function
          | Field { value = item; _ } -> ignore (value st u item); plain st item Use_stored
          | Object_spread (_, p) -> refused_form ~at:p "a spread")
        parts;
      None
  | Object_lit (parts, _) ->
      let keys = List.rev (List.fold_left (fun keys part -> match part with Field { key; _ } -> key :: keys | Object_spread _ -> keys) [] parts) in
      let n = site st u Object_literal ~position:None e ~keys in
      List.iter
        (function
          | Field { key; value = item } ->
              Option.iter (fun v -> stored st v n ~key) (value st u item);
              plain st item Use_stored
          | Object_spread (_, p) -> refused_form ~at:p "a spread")
        parts;
      Some n
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; position; _ }
    when Program_facts.Binding_table.mem st.function_units binding ->
      st.near <- Some position;
      let callee = Program_facts.Binding_table.find st.function_units binding in
      let me = st.units.(u) in
      if not (Hashtbl.mem me.callees callee) then begin
        Hashtbl.replace me.callees callee ();
        me.callee_order <- callee :: me.callee_order
      end;
      let parameters = st.units.(callee).parameter_nodes in
      elements_walked arguments ~each:(fun number a ->
          st.arguments_given <- (callee, number, a) :: st.arguments_given;
          (match value st u a with
           | Some v ->
               me.passed <- v :: me.passed;
               if number < Array.length parameters then Option.iter (fun p -> union st p v) parameters.(number)
           | None -> ());
          plain st a Use_argument);
      if is_heap (Program_facts.result_kind facts binding) then Some st.units.(callee).return_node else None
  | Call { callee; arguments; position; _ } when Ast.is_print_line callee ->
      st.near <- Some position;
      elements_walked arguments ~each:(fun _ a -> ignore (value st u a); plain st a Use_printed);
      None
  | Call { callee = Member { receiver; key; _ }; arguments; position; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) && (let w = array_method_write key in w.stores_arguments || w.grows <> Never) ->
      st.near <- Some position;
      let r = Option.get (value st u receiver) in
      elements_walked arguments ~each:(fun _ stored_value ->
          Option.iter (fun v -> mutated st v r ~key:"" ~receiver ~stored_value:(Some stored_value)) (value st u stored_value);
          plain st stored_value Use_stored);
      receiver_written st u e ~receiver ~r:(Some r) ~position:(Some position) ~growth_site:(Some Grown) (array_method_write key);
      None
  | Call { callee = Member { receiver; key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ }
    when Program_facts.is_comparator facts binding ->
      ignore (value st u receiver);
      None
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; position; _ } ->
      ignore (value st u length);
      ignore (value st u filler);
      Some (site st u Array_literal ~position:(Some position) e ~keys:[])
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ Single a; Single b ]; position; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      let r = value st u receiver in
      ignore (value st u a);
      ignore (value st u b);
      let n = site st u Array_sliced ~position:(Some position) e ~keys:[] in
      Option.iter (fun r -> union st (contents_class st r ~key:"") (contents_class st n ~key:"")) r;
      Some n
  | Call { callee = Member { receiver; key = "join"; _ }; arguments = [ Single separator ]; position; _ } ->
      ignore (value st u receiver);
      ignore (value st u separator);
      Some (site st u Joined ~position:(Some position) e ~keys:[])
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ Single a; Single b ]; position; _ }
    when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      ignore (value st u receiver);
      ignore (value st u a);
      ignore (value st u b);
      Some (site st u Sliced ~position:(Some position) e ~keys:[])
  | Call { callee = Member { receiver; key; _ }; arguments; position; _ }
    when st.answers.fresh_string_method key && Node_kinds.natural facts receiver = Some Value_kind.Text ->
      ignore (value st u receiver);
      elements_walked arguments ~each:(fun _ a -> ignore (value st u a));
      Some (site st u (if key = "split" then Split else Remade) ~position:(Some position) e ~keys:[])
  | Call { position; _ } when Option.is_some (Global_conversions.called e) -> (
      match Global_conversions.called e with
      | Some (String_of a) ->
          ignore (value st u a);
          Some (site st u Stringified ~position:(Some position) e ~keys:[])
      | Some (Number_of a) ->
          ignore (value st u a);
          direct st a Use_argument ~is_known:false ~is_top_target:false;
          None
      | None -> invalid_arg "Escapes: a conversion recognised, then not")
  | Call { callee = Name (("toNumber" | "toI32" | "toI64" | "wrapI32" | "divTrunc" | "divFloor" | "indexOfFrom"), (Global _ | Undeclared), _); arguments; _ }
  | Call { callee = Member { receiver = Name ("Math", Global _, _); _ }; arguments; _ }
    when not (is_heap_value facts e) ->
      elements_walked arguments ~each:(fun _ a -> ignore (value st u a); direct st a Use_argument ~is_known:false ~is_top_target:false);
      None
  | Call { callee = Member { receiver; key = "charCodeAt" | "indexOf" | "includes" | "lastIndexOf"; _ }; arguments; _ } when not (is_heap_value facts e) ->
      ignore (value st u receiver);
      elements_walked arguments ~each:(fun _ a -> ignore (value st u a); direct st a Use_argument ~is_known:false ~is_top_target:false);
      None
  | Call { callee; arguments; _ } ->
      (match callee with Member { receiver; _ } -> ignore (value st u receiver) | _ -> ());
      let answer = if is_heap_value facts e then Some (fresh st flag_unknown) else None in
      elements_walked arguments ~each:(fun _ a ->
          match value st u a with
          | Some v -> mark st v flag_unknown; ignore (joined st answer (Some v))
          | None -> ());
      answer
  | Optional_member _ | Optional_index _ | Optional_call _ | Chain _ -> refused_form "an optional form"
  | Function f -> refused_form ~at:f.position "a function value"
  | Written _ -> .
  | New (_, _, p) when Map_forms.is_made e -> Some (site st u Collection ~position:(Some p) e ~keys:[])
  | New (_, _, p) -> refused_form ~at:p "`new`"
  | Instance _ -> refused_form "a class instance"
  | Instance_of (_, _, _, p) -> refused_form ~at:p "`instanceof`"

let rec statement st u (s : statement) =
  match s with
  | For_of ({ iterable; _ } as loop) -> (
      match Map_forms.walked ~kind_of:(Node_kinds.natural st.facts) iterable with
      | Some (walk, collection) -> collection_walk st u loop walk collection
      | None -> plain_statement st u s)
  | _ -> plain_statement st u s

and collection_walk st u ({ pattern; body; position = at; _ } : for_of_loop) (walk : Map_forms.walk) collection =
      st.near <- Some at;
      let r = value st u collection in
      Option.iter (fun r -> st.iterations <- (at, r) :: st.iterations) r;
      let bound (t : Map_forms.target) field =
        match t.slot, r with
        | Local { binding; _ }, Some r -> Option.iter (fun x -> union st x (contents_class st r ~key:field)) (binding_node st u binding)
        | _ -> ()
      in
      (match walk, Map_forms.named pattern, Map_forms.entry_targets pattern with
       | (Keys | Items), Some t, _ -> bound t key_field
       | Values, Some t, _ -> bound t ""
       | Entries, _, Some (k, v) -> bound k key_field; bound v ""
       | _ -> refused_form ~at:at "a walk of a Map or a Set into a pattern");
      statement st u body

and written st u (w : write) : unit =
  let facts = st.facts in
  match w with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = right; position; _ } ->
      reassigned_noted st binding;
      st.near <- Some position;
      let v = value st u right in
      direct st right Use_bound ~is_known:true ~is_top_target:(Program_facts.Binding_table.mem facts.top_level binding);
      ignore (joined st (binding_node st u binding) v)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value = right; position; _ }
    when Program_facts.binding_kind facts binding = Some Value_kind.Text ->
      reassigned_noted st binding;
      st.near <- Some position;
      ignore (value st u right);
      ignore (joined st (binding_node st u binding) (Some (written_site st u Text_appended position ~keys:[])))
  | Assign { target = To_name (_, Local { binding; _ }, _); value = right; _ } ->
      reassigned_noted st binding;
      let v = value st u right in
      let x = binding_node st u binding in
      ignore (if is_heap_value facts right then joined st x v else x)
  | Assign { target = To_member (receiver, field); operator; value = right; position; _ } ->
      st.near <- Some position;
      let r = value st u receiver in
      let v = value st u right in
      (match operator, r with
       | Set, Some r -> Option.iter (fun v -> mutated st v r ~key:field ~receiver ~stored_value:(Some right)) v; plain st right Use_stored
       | Combine Add, Some r when operation_kind facts Typing_facts.Binary_operation position = Some Value_kind.Text ->
           mutated st (written_site st u Text_appended position ~keys:[]) r ~key:field ~receiver ~stored_value:None
       | _ -> ())
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = right; position; _ } ->
      st.near <- Some position;
      let r = value st u receiver in
      ignore (value st u key);
      let v = value st u right in
      (match r, v with Some r, Some v -> mutated st v r ~key:"" ~receiver ~stored_value:(Some right) | _ -> ());
      (match (Receiver_writes.item_store : Receiver_writes.write).grows with At_the_length -> st.item_stores <- (w, receiver) :: st.item_stores | Always | Never -> ());
      plain st right Use_stored
  | Assign { position; _ } -> refused_form ~at:position "an assignment"
  | Update { target = To_member (receiver, _); _ } -> ignore (value st u receiver)
  | Update { target = To_name _; _ } -> ()
  | Update { position; _ } -> refused_form ~at:position "a step of an item"
  | Destructure (_, _, p) -> refused_form ~at:p "a destructuring"

and plain_statement st u (s : statement) =
  match s with
  | Expression e -> ignore (value st u e)
  | Effect w -> written st u w
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, position)), Some init ->
              st.near <- Some position;
              if u > 0 then Program_facts.Binding_table.replace st.local_inits binding init;
              let v = value st u init in
              direct st init Use_bound ~is_known:true ~is_top_target:(u = 0 && Program_facts.Binding_table.mem st.facts.top_level binding);
              ignore (joined st (binding_node st u binding) v)
          | _ -> refused_form ~at:d.position "a declaration that binds no one name")
        declarators
  | Function_declaration { definition; _ } ->
      if u <> 0 then refused_form ~at:definition.position "a function declared inside a function"
  | If (test, yes, no) -> ignore (value st u test); statement st u yes; statement st u no
  | While { test; body; _ } -> ignore (value st u test); statement st u body
  | For { init; test; update; body; _ } ->
      statement st u init;
      Option.iter (fun e -> ignore (value st u e)) test;
      Option.iter (fun (up : loop_update) -> match up with Stepped_by w -> written st u w | Evaluated e -> ignore (value st u e)) update;
      statement st u body
  | For_of { pattern = Leaf (To_name (_, Local { binding; _ }, position)); iterable; body; position = at; _ } ->
      st.near <- Some position;
      let r = value st u iterable in
      Option.iter (fun r -> st.iterations <- (at, r) :: st.iterations) r;
      (match r, binding_node st u binding with
       | Some r, Some x -> union st x (if Node_kinds.natural st.facts iterable = Some Value_kind.Text then r else contents_class st r ~key:"")
       | _ -> ());
      statement st u body
  | For_of { position; _ } -> refused_form ~at:position "a for-of into a pattern"
  | Block_statement { statements; _ } -> List.iter (statement st u) statements
  | Return Undefined -> ()
  | Return e ->
      if u > 0 then st.returns <- (u, e) :: st.returns;
      (match value st u e with Some n -> union st n st.units.(u).return_node | None -> ());
      plain st e Use_returned
  | Break _ | Continue _ | Empty -> ()
  | Switch { discriminant; cases; _ } ->
      ignore (value st u discriminant);
      List.iter
        (fun (case : case) ->
          Option.iter (fun e -> ignore (value st u e)) case.test;
          List.iter (statement st u) case.statements)
        cases
  | Throw (_, p) -> refused_form ~at:p "throw"
  | Try _ -> refused_form "try"
  | Labelled _ -> refused_form "a label on a statement that is not a loop"

let flowed_down st =
  let work = Queue.create () in
  for n = 0 to st.parent.length - 1 do if find st n = n then Queue.add n work done;
  while not (Queue.is_empty work) do
    let r = Queue.pop work in
    let f = st.flags.items.(r) in
    let down = (if f land (flag_top lor flag_under_global) <> 0 then flag_under_global else 0) lor (f land (flag_unknown lor flag_global_read lor flag_page_passed)) in
    if down <> 0 then
      List.iter
        (fun (_, c) ->
          let c = find st c in
          let before = st.flags.items.(c) in
          if before lor down <> before then begin
            st.flags.items.(c) <- before lor down;
            Queue.add c work
          end)
        st.fields.(r)
  done

type holder = Named of Binding.t | Iterated of Lexer.source_position

type t = {
  all : site array;
  trapped_appends : write list;
  at_place : (int * int, int) Hashtbl.t;
  at_object : int Physical.t;
  at_boxed : int Physical.t;
  site_roots : int array;
  members : (int, Binding.t) Hashtbl.t;
  parents : (int, int) Hashtbl.t;
  iterated : (int, Lexer.source_position) Hashtbl.t;
  kept_parameters : (string, bool array) Hashtbl.t;
  called : (string, string list) Hashtbl.t;
  global_uses : Global_uses.t;
}

type context = Whole_program | Frames_only of (string, unit) Hashtbl.t

let walked (context : context) (read : Kava_program.read) (facts : Program_facts.t) ~(answers : backend_answers) : t =
  let functions = Array.of_list facts.function_order in
  let function_units = Program_facts.Binding_table.create 16 in
  Program_facts.Binding_table.iter (fun binding (order, _) -> Program_facts.Binding_table.replace function_units binding (order + 1)) facts.functions;
  let found = read.typed.ruled.owned.found in
  let st =
    { facts; answers; parent = Ints.create (); size = Ints.create (); flags = Ints.create (); fields = Array.make 64 []; field_index = Hashtbl.create 256; field_count = Ints.create (); units = [||]; function_units;
      bindings = Hashtbl.create 256; made = []; made_count = 0;
      positioned = Hashtbl.create 256; objects = Physical.create 64; boxes = Physical.create 16; near = None; lent = Program_facts.Binding_table.create 8;
      owned = Program_facts.Binding_table.create 8; handovers = Hashtbl.create 16; met = Hashtbl.create 16; iterations = []; mutations = []; local_inits = Program_facts.Binding_table.create 64; reassigned = Program_facts.Binding_table.create 16; returns = []; arguments_given = []; item_stores = []; growths = [];
      is_frames = (match context with Whole_program -> false | Frames_only _ -> true) }
  in
  st.units <-
    Array.init (Array.length functions + 1) (fun i ->
        let return_node = fresh st 0 in
        if i = 0 then { name = "_start"; parameter_nodes = [||]; return_node; passed = []; callees = Hashtbl.create 8; callee_order = [] }
        else
          let f = functions.(i - 1) in
          { name = f.definition.name; return_node; passed = []; callees = Hashtbl.create 8; callee_order = [];
            parameter_nodes = Array.of_list (Long_lists.mapi (fun number _ -> binding_node st i (Binding.nth f.definition.base number)) f.definition.parameters.names) });
  let units = st.units in
  List.iter
    (fun (h : Ownership_facts.held) ->
      match h.mode with
      | Lent | In_out -> Program_facts.Binding_table.replace st.lent h.binding ()
      | Owned | Owned_const -> Program_facts.Binding_table.replace st.owned h.binding ())
    found.held;
  List.iter (fun (h : Ownership_facts.handover) -> Hashtbl.replace st.handovers (Binding.to_int h.binding, h.at.offset) h) found.handovers;
  let is_walked (f : Program_facts.top_function) : bool = match context with Whole_program -> true | Frames_only reached -> Hashtbl.mem reached f.definition.name in
  Array.iteri
    (fun i (f : Program_facts.top_function) ->
      if is_walked f then begin
        st.near <- Some f.definition.position;
        List.iter (statement st (i + 1)) f.definition.statements
      end)
    functions;
  st.near <- None;
  (match context with Whole_program -> List.iter (statement st 0) read.compilers_tree.statements | Frames_only _ -> ());
  (match context with
   | Whole_program ->
       Hashtbl.iter
         (fun key (h : Ownership_facts.handover) ->
           if not (Hashtbl.mem st.met key) then
             match h.into with
             | Thrown | Unpacked | Captured -> refused_form ~at:h.at (Printf.sprintf "the handover of `%s`" h.name)
             | Own_argument _ | Returned | Stored | Bound _ | Printed ->
                 kava_fault (Printf.sprintf "the handover of `%s` at line %d, which the walk never met" h.name h.at.line))
         st.handovers
   | Frames_only _ -> ());
  Hashtbl.iter
    (fun (binding, _) (h : Ownership_facts.handover) ->
      match h.into, Hashtbl.find_opt st.bindings binding with
      | Own_argument { callee = None; _ }, Some (n, _) -> mark st n flag_unknown
      | _ -> ())
    st.handovers;
  List.iter
    (fun binding ->
      let flag =
        match context with
        | Whole_program -> flag_top
        | Frames_only _ -> if Global_uses.is_given_new_value st.facts.global_uses binding then flag_top else flag_global_read
      in
      match Hashtbl.find_opt st.bindings (Binding.to_int binding) with Some (n, _) -> mark st n flag | None -> ())
    (Global_uses.named st.facts.global_uses);
  let kept_frame = Hashtbl.create 4 in
  List.iter (fun name -> Hashtbl.replace kept_frame name ()) facts.keep;
  (match context with
   | Whole_program -> ()
   | Frames_only _ ->
       let exported = Hashtbl.create 8 in
       List.iter (fun name -> if not (Hashtbl.mem kept_frame name) then Hashtbl.replace exported name ()) facts.exports;
       Array.iter
         (fun (f : unit_facts) -> if Hashtbl.mem exported f.name then Array.iter (Option.iter (fun n -> mark st n flag_page_passed)) f.parameter_nodes)
         units);
  flowed_down st;
  let growths_of_start_blocks = Hashtbl.create 8 in
  let trapped_appends = ref [] in
  (match context with
   | Whole_program -> ()
   | Frames_only _ ->
       let new_answers = Hashtbl.create 16 in
       let new_parameters = Hashtbl.create 16 in
       let parameter_at = Program_facts.Binding_table.create 16 in
       Array.iteri
         (fun i (f : Program_facts.top_function) ->
           List.iteri (fun number _ -> Program_facts.Binding_table.replace parameter_at (Binding.nth f.definition.base number) (i + 1, number)) f.definition.parameters.names)
         functions;
       let rec is_new_block (e : expression) : bool =
         match e with
         | Array_lit _ | Object_lit _ | New _ -> true
         | Call { callee = Name (_, Local { binding; _ }, _); _ } -> (
             match Program_facts.Binding_table.find_opt st.function_units binding with Some c -> Hashtbl.mem new_answers c | None -> false)
         | Name (_, Local { binding; _ }, _) -> (
             (not (Program_facts.Binding_table.mem st.reassigned binding))
             &&
             match Program_facts.Binding_table.find_opt parameter_at binding with
             | Some key -> Hashtbl.mem new_parameters key
             | None -> ( match Program_facts.Binding_table.find_opt st.local_inits binding with Some init -> is_new_block init | None -> false))
         | _ -> false
       in
       let returns = Hashtbl.create 16 in
       List.iter (fun (u, e) -> Hashtbl.add returns u e) st.returns;
       let given = Hashtbl.create 16 in
       let given_keys = Hashtbl.create 16 in
       List.iter (fun (c, number, a) -> Hashtbl.add given (c, number) a; Hashtbl.replace given_keys (c, number) ()) st.arguments_given;
       let candidates =
         let page_passed name = List.mem name facts.exports && not (Hashtbl.mem kept_frame name) in
         let given_by_frames = Hashtbl.fold (fun ((c, _) as key) () keys -> if page_passed st.units.(c).name then keys else key :: keys) given_keys [] in
         let given_by_page = ref [] in
         Array.iteri
           (fun c (f : unit_facts) ->
             if Hashtbl.mem kept_frame f.name then
               Array.iteri (fun number _ -> if not (Hashtbl.mem given_keys (c, number)) then given_by_page := (c, number) :: !given_by_page) f.parameter_nodes)
           st.units;
         Long_lists.append !given_by_page given_by_frames
       in
       let answers_before = ref (-1) in
       while Hashtbl.length new_answers > !answers_before do
         answers_before := Hashtbl.length new_answers;
         Hashtbl.reset new_parameters;
         List.iter (fun key -> Hashtbl.replace new_parameters key ()) candidates;
         let removed = ref 1 in
         while !removed > 0 do
           removed := 0;
           List.iter
             (fun key ->
               if Hashtbl.mem new_parameters key && not (List.for_all is_new_block (Hashtbl.find_all given key)) then begin
                 Hashtbl.remove new_parameters key;
                 incr removed
               end)
             candidates
         done;
         let added = ref 1 in
         while !added > 0 do
           added := 0;
           Array.iteri
             (fun u _ ->
               let answers = Hashtbl.find_all returns u in
               if u > 0 && answers <> [] && (not (Hashtbl.mem new_answers u)) && List.for_all is_new_block answers then begin
                 Hashtbl.replace new_answers u ();
                 incr added
               end)
             st.units
         done
       done;
       List.iter (fun (grown, receiver) -> if not (is_new_block receiver) then Hashtbl.replace growths_of_start_blocks grown ()) st.growths;
       List.iter (fun (store, receiver) -> if not (is_new_block receiver) then trapped_appends := store :: !trapped_appends) st.item_stores;
       List.iter
         (fun (m : mutation) ->
           if st.flags.items.(find st m.container) land (flag_global_read lor flag_page_passed) <> 0 && not (is_new_block m.receiver) && not m.is_global_stored then
             mark st (contents_class st m.container ~key:m.field) flag_under_global)
         st.mutations;
       flowed_down st);
  let parents = Hashtbl.create 256 in
  for n = 0 to st.parent.length - 1 do
    if find st n = n then List.iter (fun (_, c) -> Hashtbl.add parents (find st c) n) st.fields.(n)
  done;
  let roles = Hashtbl.create 256 in
  Array.iteri
    (fun u (f : unit_facts) ->
      Hashtbl.add roles (find st f.return_node, u) (-1);
      Array.iteri (fun number node -> Option.iter (fun n -> Hashtbl.add roles (find st n, u) number) node) f.parameter_nodes;
      List.iter (fun n -> Hashtbl.add roles (find st n, u) (-2)) f.passed)
    units;
  let component = Hashtbl.create 256 in
  let component_members = Hashtbl.create 256 in
  let () =
    let index = Hashtbl.create 256 and low = Hashtbl.create 256 and on_stack = Hashtbl.create 256 in
    let stack = ref [] and next = ref 0 and count = ref 0 in
    let visit root =
      let enter v =
        Hashtbl.replace index v !next; Hashtbl.replace low v !next; incr next;
        stack := v :: !stack; Hashtbl.replace on_stack v ()
      in
      enter root;
      let frames = ref [ (root, ref (Hashtbl.find_all parents root)) ] in
      while !frames <> [] do
        match !frames with
        | [] -> ()
        | (v, rest) :: outer -> (
            match !rest with
            | w :: more ->
                rest := more;
                if not (Hashtbl.mem index w) then begin enter w; frames := (w, ref (Hashtbl.find_all parents w)) :: !frames end
                else if Hashtbl.mem on_stack w then Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index w))
            | [] ->
                frames := outer;
                (match outer with (u, _) :: _ -> Hashtbl.replace low u (min (Hashtbl.find low u) (Hashtbl.find low v)) | [] -> ());
                if Hashtbl.find low v = Hashtbl.find index v then begin
                  let c = !count in
                  incr count;
                  let rec pop () =
                    match !stack with
                    | w :: below ->
                        stack := below; Hashtbl.remove on_stack w;
                        Hashtbl.replace component w c; Hashtbl.add component_members c w;
                        if w <> v then pop ()
                    | [] -> ()
                  in
                  pop ()
                end)
      done
    in
    for n = 0 to st.parent.length - 1 do if find st n = n && not (Hashtbl.mem index n) then visit n done
  in
  let above = Hashtbl.create 256 in
  let roles_above r u =
    let start = Hashtbl.find component (find st r) in
    let pending = ref [ (start, false) ] in
    while !pending <> [] do
      match !pending with
      | [] -> ()
      | (c, is_ready) :: rest ->
          pending := rest;
          if not (Hashtbl.mem above (c, u)) then begin
            let holding =
              List.sort_uniq compare
                (List.concat_map (fun m -> List.filter_map (fun p -> let pc = Hashtbl.find component p in if pc = c then None else Some pc) (Hashtbl.find_all parents m)) (Hashtbl.find_all component_members c))
            in
            if is_ready then begin
              let own = List.concat_map (fun m -> Hashtbl.find_all roles (m, u)) (Hashtbl.find_all component_members c) in
              let inherited = List.concat_map (fun pc -> Hashtbl.find above (pc, u)) holding in
              Hashtbl.replace above (c, u) (List.sort_uniq compare (List.rev_append own inherited))
            end
            else pending := List.rev_append (List.rev_map (fun pc -> (pc, false)) holding) ((c, true) :: rest)
          end
    done;
    Hashtbl.find above (start, u)
  in
  let made = Array.of_list (List.rev st.made) in
  let outcome_of_site (m : made) =
    let r = find st m.made_node in
    let flags = st.flags.items.(r) in
    let above = roles_above r m.made_unit in
    let is_returned : bool = m.made_unit > 0 && List.mem (-1) above in
    let is_global : bool =
      flags land (flag_top lor flag_under_global) <> 0
      || ((m.made_form = Grown || m.made_form = Collection_grown) && flags land flag_global_read <> 0 && Hashtbl.mem growths_of_start_blocks m.made_node)
    in
    let is_page_array : bool =
      m.made_form = Grown && flags land flag_page_passed <> 0 && Hashtbl.mem growths_of_start_blocks m.made_node
    in
    let is_in_parameter : bool = List.exists (fun role -> role >= 0) above in
    let is_unknown : bool = flags land flag_unknown <> 0 in
    let reasons =
      List.filter_map (fun (is_reason, reason) -> if is_reason then Some reason else None)
        [ (is_returned, Returned); (is_global, Into_global); (is_page_array, Into_page_array); (is_in_parameter, Into_heap); (is_unknown, Unknown_call) ]
    in
    if reasons <> [] then Escapes reasons else if List.mem (-2) above then Passed_down else Local
  in
  let kept_parameters = Hashtbl.create 16 in
  Array.iteri
    (fun u (f : unit_facts) ->
      Hashtbl.replace kept_parameters f.name
        (Array.mapi
           (fun number node ->
             match node with
             | None -> false
             | Some n ->
                 let r = find st n in
                 st.flags.items.(r) land (flag_top lor flag_under_global lor flag_unknown) <> 0
                 || List.exists (fun role -> role = -1 || (role >= 0 && role <> number)) (roles_above r u))
           f.parameter_nodes))
    units;
  let all =
    Array.map
      (fun m -> { form = m.made_form; owner = units.(m.made_unit).name; position = m.made_position; near = m.made_near; keys = m.made_keys; outcome = outcome_of_site m })
      made
  in
  let members = Hashtbl.create 256 in
  Hashtbl.iter (fun _ (n, binding) -> Hashtbl.add members (find st n) binding) st.bindings;
  let iterated = Hashtbl.create 16 in
  List.iter (fun (at, r) -> Hashtbl.add iterated (find st r) at) st.iterations;
  let site_roots = Array.map (fun m -> find st m.made_node) made in
  let called = Hashtbl.create 16 in
  Array.iter (fun (f : unit_facts) -> Hashtbl.replace called f.name (List.rev_map (fun c -> units.(c).name) f.callee_order)) units;
  { all; trapped_appends = !trapped_appends; at_place = st.positioned; at_object = st.objects; at_boxed = st.boxes; site_roots; members; parents; iterated; kept_parameters; called;
    global_uses = st.facts.global_uses }

let of_program read facts ~answers = walked Whole_program read facts ~answers
let of_frames read facts ~answers ~reached =
  let names = Hashtbl.create 16 in
  List.iter (fun name -> Hashtbl.replace names name ()) reached;
  walked (Frames_only names) read facts ~answers

let site_number t (e : expression) =
  let at form (p : Lexer.source_position) = Hashtbl.find_opt t.at_place (form_number form, p.offset) in
  match if Physical.length t.at_boxed = 0 then None else Physical.find_opt t.at_boxed e with
  | Some n -> Some n
  | None ->
  match e with
  | Object_lit _ -> Physical.find_opt t.at_object e
  | Array_lit (_, p) -> at Array_literal p
  | Template (_, _ :: _, p :: _) -> at Templated p
  | Template (_, _, _) -> Physical.find_opt t.at_object e
  | Binary { position; _ } -> at Text_joined position
  | Call { position; _ } when (match Global_conversions.called e with Some (String_of _) -> true | _ -> false) -> at Stringified position
  | Call { callee = Member { key; _ }; position; _ }
    when (match Receiver_writes.of_method key with Some { grows = Always; _ } -> true | _ -> false) -> (
      match at Grown position with Some n -> Some n | None -> at Collection_grown position)
  | Call { callee = Member { receiver = New _; key = "fill"; _ }; position; _ } -> at Array_literal position
  | Call { callee = Member { key = "join"; _ }; position; _ } -> at Joined position
  | Call { callee = Member { key = "slice"; _ }; position; _ } -> (
      match at Sliced position with Some n -> Some n | None -> at Array_sliced position)
  | Call { callee = Member { key = "split"; _ }; position; _ } -> at Split position
  | Call { callee = Member { key; _ }; position; _ } when Text_methods.is_remade key -> at Remade position
  | Index { position; _ } -> at Remade position
  | New (_, _, position) -> at Collection position
  | _ -> None

let write_site_number t (w : write) =
  match w with Assign { position; _ } -> Hashtbl.find_opt t.at_place (form_number Text_appended, position.offset) | Update _ | Destructure _ -> None

let site_at t e = Option.map (fun n -> t.all.(n)) (site_number t e)
let write_site_index = write_site_number
let site_of_index t n = t.all.(n)
let site_class_of_index t n = t.site_roots.(n)
let site_class t e = Option.map (fun n -> t.site_roots.(n)) (site_number t e)
let site_index = site_number
let sites t = Array.to_list t.all

let trapped_appends t = t.trapped_appends

let kept t name number =
  match Hashtbl.find_opt t.kept_parameters name with
  | Some k when number >= 0 && number < Array.length k -> k.(number)
  | _ -> invalid_arg (Printf.sprintf "Escapes.kept: no parameter %d of `%s`" number name)

let is_named_by_a_function t binding : bool = Global_uses.is_named t.global_uses binding

let callees t name = Option.value ~default:[] (Hashtbl.find_opt t.called name)

let rec holders t e = match site_number t e with None -> [] | Some n -> holders_of_index t n

and holders_of_index t n =
  match Some n with
  | None -> []
  | Some n ->
      let seen = Hashtbl.create 8 in
      let found = ref [] in
      let pending = ref [ t.site_roots.(n) ] in
      while !pending <> [] do
        match !pending with
        | [] -> ()
        | r :: rest ->
            pending := rest;
            if not (Hashtbl.mem seen r) then begin
              Hashtbl.replace seen r ();
              List.iter (fun b -> found := Named b :: !found) (Hashtbl.find_all t.members r);
              List.iter (fun at -> found := Iterated at :: !found) (Hashtbl.find_all t.iterated r);
              pending := List.rev_append (Hashtbl.find_all t.parents r) !pending
            end
      done;
      List.sort_uniq compare !found

