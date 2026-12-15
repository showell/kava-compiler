(* Escape facts for the wasm lowering: escapes.mli says what they are. The
   algorithm, in the order it runs (the W8 plan's section 3):

   1. One walk a function, the top-level functions first and `_start`
      last (so `_start` knows which top-level bindings a function reads).
      A union-find covers the function's heap-kind bindings, its sites
      and the fresh values it meets. `x = e` joins x's class with e's. A
      call's result is a fresh class, a value this function didn't make.
      Each class has a contents class a field (Steensgaard's points-to,
      field by field; an array's items are its one field, ""): what is
      stored into its values (`c.k = v`, `c[i] = v`, `c.push(v)`, a
      literal's items) joins that field's contents, and an item or field
      read is them, so `o.k = s; return o.k` returns s's class. Joining
      two classes joins their fields' contents too. A container and what it holds
      stay apart: a fresh object holding a global's value is not itself
      kept where the global is.
   2. A container's fate flows down to its contents, never up: the
      contents of a returned, kept or global value escape with it, and
      the contents of a parameter's or a call's result's value are memory
      this function didn't make (Into_heap), so a value pushed onto a
      parameter's array escapes while the parameter stays not kept.
   3. Summaries, callee first over Tarjan's components, a worklist inside
      one. A parameter's summary is the paths of field keys below it (the
      empty path, itself) whose class its function keeps: returned,
      written to a global, passed on to a keeper, or shared with another
      parameter's, a call result's or a global's field closure. At each
      call, the caller's class along each path of the argument (and all
      below it) is marked Kept_by_callee, which may add paths to the
      caller's own parameters' summaries in turn; each (parameter, path)
      is added once.
   4. Globals: from each class holding a top-level binding, a value
      reaches what its fields hold, the parameters it is passed to, the
      results of calls to a function returning it, and (when it is kept
      inside a global, not merely a global's value) the arguments given
      to a parameter in its class.
   5. Outcomes, from each site's class.

   Each part is linear: a walk a function, union-find with path halving
   and union by size, Tarjan once, each parameter Kept at most once and
   each edge looked at once, each class reached once.

   Precision: classes are flow-insensitive (a conditional joins its two
   arms, `t = p` joins t with p), which costs frees, never correctness. *)

open Ast

type form = Array_literal | Object_literal | Text_joined | Text_appended | Templated | Sliced | Joined | Grown

type reason =
  | Returned
  | Into_global
  | Into_global_value
  | Into_heap
  | Kept_by_callee of { callee : string; number : int }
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

let reason_text = function
  | Returned -> "returned"
  | Into_global -> "into a global"
  | Into_global_value -> "into a global's value"
  | Into_heap -> "into the heap"
  | Kept_by_callee { callee; number } -> Printf.sprintf "kept by %s's parameter %d" callee number
  | Unknown_call -> "an unknown call"

let kava_fault what = invalid_arg ("Escapes: kava's fault: " ^ what)
let refused_form what = invalid_arg ("Escapes: " ^ what ^ ", a form Lower_refusals refuses")

(* A class's flags, kept on its root and joined at each union. *)
let flag_parameter = 1
let flag_result = 2
let flag_top = 4
let flag_returned = 8
let flag_unknown = 16
let flag_into_heap = 32
let flag_into_global = 64
(* The contents of a value some caller keeps (step 3's Kept_by_callee). *)
let flag_kept_inside = 128

(* A growable array of ints. *)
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

(* A table keyed by the node itself, for object literals, which carry no
   place of their own (a finding for the front end: Object_lit has no
   position). *)
module Physical = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

let form_number = function
  | Array_literal -> 0 | Object_literal -> 1 | Text_joined -> 2 | Text_appended -> 3
  | Templated -> 4 | Sliced -> 5 | Joined -> 6 | Grown -> 7

type made = {
  made_form : form;
  made_unit : int;
  made_position : Lexer.source_position option;
  made_near : Lexer.source_position option;
  made_keys : string list;
  made_node : int;
}

(* A function (unit 0 is `_start`): its name, its parameters' nodes (a
   parameter of no heap kind has none), its callees and the nodes it
   returns. *)
type unit_facts = {
  name : string;
  parameter_nodes : int option array;
  mutable unit_callees : int list;
  mutable returns : int list;
}

(* A use of a name that kava's ownership facts speak to. *)
type use = Use_returned | Use_stored | Use_bound | Use_argument of { known : bool } | Use_printed

type state = {
  facts : Program_facts.t;
  parent : Ints.t;
  size : Ints.t;
  flags : Ints.t;
  mutable fields : (string * int) list array;  (* a root's contents classes, by field *)
  units : unit_facts array;
  function_units : int Program_facts.Binding_table.t;  (* a top-level function's binding: its unit *)
  bindings : (int * int, int * Binding.t) Hashtbl.t;  (* (unit, binding): its node, and the binding *)
  read_by_functions : unit Program_facts.Binding_table.t;  (* the top-level bindings a function reads *)
  mutable made : made list;  (* newest first *)
  mutable made_count : int;
  positioned : (int * int, int) Hashtbl.t;  (* (form, offset): the site's number *)
  objects : int Physical.t;
  edge_from : Ints.t;  (* an argument's node *)
  edge_caller : Ints.t;
  edge_callee : Ints.t;
  edge_number : Ints.t;
  edge_call : Ints.t;  (* the call's place, its identity among the edges *)
  mutable results : (int * int) list;  (* (a call's result's node, its callee's unit) *)
  mutable near : Lexer.source_position option;
  lent : unit Program_facts.Binding_table.t;  (* `lent` and `inout` parameters *)
  owned : unit Program_facts.Binding_table.t;  (* `own` variables and parameters *)
  handovers : (int * int, Ownership_facts.handover) Hashtbl.t;  (* (binding, its name's offset) *)
  met : (int * int, unit) Hashtbl.t;
  mutable lent_arguments : (Binding.t * int * int) list;
  mutable iterations : (Lexer.source_position * int) list;  (* each for-of's place and its iterable's node *)  (* a lent name passed: (binding, callee unit, number) *)
}

(* ---- Union-find. ---- *)

let fresh st flags =
  let n = st.parent.length in
  Ints.push st.parent n;
  Ints.push st.size 1;
  Ints.push st.flags flags;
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

(* Joins two classes and, in turn, their contents, without recursion. *)
let union st a b =
  let pending = ref [ (a, b) ] in
  while !pending <> [] do
    match !pending with
    | [] -> ()
    | (a, b) :: rest ->
        pending := rest;
        let ra = find st a and rb = find st b in
        if ra <> rb then begin
          let big, small = if st.size.items.(ra) >= st.size.items.(rb) then ra, rb else rb, ra in
          st.parent.items.(small) <- big;
          st.size.items.(big) <- st.size.items.(big) + st.size.items.(small);
          st.flags.items.(big) <- st.flags.items.(big) lor st.flags.items.(small);
          (* The smaller class's fields move to the bigger, each once. *)
          List.iter
            (fun (key, c) ->
              match List.assoc_opt key st.fields.(big) with
              | Some held -> pending := (held, c) :: !pending
              | None -> st.fields.(big) <- (key, c) :: st.fields.(big))
            st.fields.(small);
          st.fields.(small) <- []
        end
  done

(* [n]'s contents class, made on first need. *)
let contents_class st n ~key =
  let r = find st n in
  match List.assoc_opt key st.fields.(r) with
  | Some c -> find st c
  | None ->
      let c = fresh st 0 in
      st.fields.(r) <- (key, c) :: st.fields.(r);
      c

let mark st n flag =
  let r = find st n in
  st.flags.items.(r) <- st.flags.items.(r) lor flag


(* ---- Kinds. ---- *)

let is_heap (kind : Value_kind.t option) : bool =
  match kind with Some (Text_boxed | Array_boxed _ | Object_boxed _) -> true | _ -> false

let operation_kind (facts : Program_facts.t) operation position =
  match Typing_facts.Site_map.find_opt { operation; position } facts.typing.operation_shapes with
  | Some shape -> Value_kind.of_shape shape
  | None -> None

(* Whether [e]'s value is on the heap. A `+` is read at its own site, never
   through Node_kinds.natural, which walks a chain of `+` once a level. *)
let rec is_heap_value (facts : Program_facts.t) (e : expression) : bool =
  match e with
  | Binary { operator = Add; position; _ } -> operation_kind facts Typing_facts.Binary_operation position = Some Value_kind.Text_boxed
  | Binary _ | Unary _ | Logical _ | Number _ | Boolean _ | Null | Undefined -> false
  | Conditional (_, yes, no) -> is_heap_value facts yes || is_heap_value facts no
  | _ -> is_heap (Node_kinds.natural facts e)

(* ---- kava's ownership facts. ---- *)

let agrees (into : Ownership_facts.into) use : bool =
  match into, use with
  | Returned, Use_returned | Stored, Use_stored | Bound _, Use_bound | Printed, Use_printed -> true
  | Own_argument { callee = Some _; _ }, Use_argument { known = true } -> true
  | Own_argument { callee = None; _ }, Use_argument { known = false } -> true
  | (Returned | Stored | Bound _ | Printed | Own_argument _ | Thrown | Unpacked | Captured), _ -> false

let use_text = function
  | Use_returned -> "returned" | Use_stored -> "stored" | Use_bound -> "bound"
  | Use_argument _ -> "passed" | Use_printed -> "printed"

(* [e] used as [use]: held against kava's facts when it names a `lent`,
   `inout` or owned variable. A lent or inout parameter is never kept by
   its function, so returning it, storing it or writing it to a top-level
   binding is kava's fault. That check reads the name itself, never its
   class: classes are flow-insensitive, so `t = p; t = t + x; return t`
   puts p in the class of the site returned though p itself is not, and a
   class check would call kava wrong there (kava refuses `t = p` for a
   lent p today, test_wasm_escapes holds that; the name check stays right
   whatever route joins the classes). An owned variable's use here
   is its handover, when kava recorded one at that place, of the same
   form; one returned or stored with none is kava's fault. *)
let direct st (e : expression) use ~callee ~number ~is_top_target =
  match e with
  | Name (name, Local { binding; _ }, position) ->
      if Program_facts.Binding_table.mem st.lent binding then begin
        match use with
        | Use_returned | Use_stored -> kava_fault (Printf.sprintf "the lent `%s` %s (line %d)" name (use_text use) position.line)
        | Use_bound when is_top_target -> kava_fault (Printf.sprintf "the lent `%s` written to a top-level binding (line %d)" name position.line)
        | Use_argument { known = true } -> st.lent_arguments <- (binding, callee, number) :: st.lent_arguments
        | Use_bound | Use_argument _ | Use_printed -> ()
      end
      else if Program_facts.Binding_table.mem st.owned binding then begin
        let key = (Binding.to_int binding, position.offset) in
        match Hashtbl.find_opt st.handovers key with
        | Some h ->
            if not (agrees h.into use) then
              kava_fault (Printf.sprintf "the owned `%s` %s where kava's handover says otherwise (line %d)" name (use_text use) position.line);
            Hashtbl.replace st.met key ()
        | None -> (
            match use with
            | Use_returned | Use_stored -> kava_fault (Printf.sprintf "the owned `%s` %s with no handover (line %d)" name (use_text use) position.line)
            | Use_bound | Use_argument _ | Use_printed -> ())
      end
  | _ -> ()

(* ---- The walk. ---- *)

let binding_node st u binding =
  if not (is_heap (Program_facts.binding_kind st.facts binding)) then None
  else
    let key = (u, Binding.to_int binding) in
    match Hashtbl.find_opt st.bindings key with
    | Some (n, _) -> Some n
    | None ->
        let is_top : bool = Program_facts.Binding_table.mem st.facts.top_level binding in
        if is_top && u > 0 then Program_facts.Binding_table.replace st.read_by_functions binding ();
        let global : bool = is_top && (u > 0 || Program_facts.Binding_table.mem st.read_by_functions binding) in
        let n = fresh st (if global then flag_top else 0) in
        Hashtbl.replace st.bindings key (n, binding);
        Some n

let site st u form ~position (e : expression) ~keys =
  let n = fresh st 0 in
  let number = st.made_count in
  st.made <- { made_form = form; made_unit = u; made_position = position; made_near = st.near; made_keys = keys; made_node = n } :: st.made;
  st.made_count <- number + 1;
  (match position with
   | Some (p : Lexer.source_position) -> Hashtbl.replace st.positioned (form_number form, p.offset) number
   | None -> Physical.replace st.objects e number);
  n

let stored st value container ~key = union st value (contents_class st container ~key)

let returned st u n =
  mark st n flag_returned;
  st.units.(u).returns <- n :: st.units.(u).returns

let rec value st u (e : expression) : int option =
  let facts = st.facts in
  match e with
  | Number _ | Boolean _ | Text _ -> None
  | Null | Undefined -> None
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
  | Logical (_, left, right) -> ignore (value st u left); ignore (value st u right); None
  | Conditional (test, yes, no) -> (
      ignore (value st u test);
      let a = value st u yes in
      let b = value st u no in
      match a, b with
      | Some a, Some b -> union st a b; Some a
      | Some a, None -> Some a
      | None, b -> b)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = right; position; _ } -> (
      st.near <- Some position;
      let v = value st u right in
      let is_top_target : bool = Program_facts.Binding_table.mem facts.top_level binding in
      direct st right Use_bound ~callee:0 ~number:0 ~is_top_target;
      (* An `inout` parameter written hands the value to its caller. *)
      if Program_facts.Binding_table.mem st.lent binding then Option.iter (fun v -> mark st v flag_returned) v;
      match binding_node st u binding, v with
      | Some x, Some v -> union st x v; Some x
      | x, _ -> x)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value = right; position; _ }
    when Program_facts.binding_kind facts binding = Some Value_kind.Text_boxed ->
      st.near <- Some position;
      ignore (value st u right);
      let x = Option.get (binding_node st u binding) in
      let made = site st u Text_appended ~position:(Some position) e ~keys:[] in
      if Program_facts.Binding_table.mem st.lent binding then mark st made flag_returned;
      union st x made;
      Some x
  | Assign { target = To_name (_, Local { binding; _ }, _); value = right; _ } ->
      ignore (value st u right);
      binding_node st u binding
  | Assign { target = To_member (receiver, field); operator; value = right; position; _ } ->
      st.near <- Some position;
      let r = value st u receiver in
      let v = value st u right in
      (match operator, r with
       | Set, Some r -> (match v with Some v -> stored st v r ~key:field | None -> ()); direct st right Use_stored ~callee:0 ~number:0 ~is_top_target:false
       | Combine Add, Some r when operation_kind facts Typing_facts.Binary_operation position = Some Value_kind.Text_boxed ->
           stored st (site st u Text_appended ~position:(Some position) e ~keys:[]) r ~key:field
       | _ -> ());
      v
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = right; position; _ } ->
      st.near <- Some position;
      let r = value st u receiver in
      ignore (value st u key);
      let v = value st u right in
      (match r, v with Some r, Some v -> stored st v r ~key:"" | _ -> ());
      direct st right Use_stored ~callee:0 ~number:0 ~is_top_target:false;
      v
  | Assign { position; _ } -> refused_form (Printf.sprintf "an assignment (line %d)" position.line)
  | Update { target = To_member (receiver, _); _ } -> ignore (value st u receiver); None
  | Update { target = To_name _; _ } -> None
  | Update { position; _ } -> refused_form (Printf.sprintf "a step of an item (line %d)" position.line)
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> Some (fresh st flag_top)
  | Member { receiver = Name ("Math", Global _, _); _ } -> None
  | Member { receiver; key = "length"; _ } when not (is_heap_value facts e) -> ignore (value st u receiver); None
  | Member { receiver; key; _ } -> (
      let r = value st u receiver in
      match r with Some r when is_heap_value facts e -> Some (contents_class st r ~key) | _ -> None)
  | Index { receiver; key; _ } -> (
      let r = value st u receiver in
      ignore (value st u key);
      match r with Some r when is_heap_value facts e -> Some (contents_class st r ~key:"") | _ -> None)
  | Array_lit (items, position) ->
      let n = site st u Array_literal ~position:(Some position) e ~keys:[] in
      List.iter
        (function
          | Single item ->
              (match value st u item with Some v -> stored st v n ~key:"" | None -> ());
              direct st item Use_stored ~callee:0 ~number:0 ~is_top_target:false
          | Spread (_, p) -> refused_form (Printf.sprintf "a spread (line %d)" p.line))
        items;
      Some n
  | Object_lit parts ->
      let keys = List.rev (List.fold_left (fun keys part -> match part with Field { key; _ } -> key :: keys | Object_spread _ -> keys) [] parts) in
      let n = site st u Object_literal ~position:None e ~keys in
      List.iter
        (function
          | Field { key; value = item } ->
              (match value st u item with Some v -> stored st v n ~key | None -> ());
              direct st item Use_stored ~callee:0 ~number:0 ~is_top_target:false
          | Object_spread (_, p) -> refused_form (Printf.sprintf "a spread (line %d)" p.line))
        parts;
      Some n
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; position; _ }
    when Program_facts.Binding_table.mem st.function_units binding ->
      st.near <- Some position;
      let callee = Program_facts.Binding_table.find st.function_units binding in
      if not (List.mem callee st.units.(u).unit_callees) then st.units.(u).unit_callees <- callee :: st.units.(u).unit_callees;
      List.iteri
        (fun number argument ->
          match argument with
          | Single a ->
              (match value st u a with
               | Some v ->
                   Ints.push st.edge_from v;
                   Ints.push st.edge_caller u;
                   Ints.push st.edge_callee callee;
                   Ints.push st.edge_number number;
                   Ints.push st.edge_call position.offset
               | None -> ());
              direct st a (Use_argument { known = true }) ~callee ~number ~is_top_target:false
          | Spread (_, p) -> refused_form (Printf.sprintf "a spread (line %d)" p.line))
        arguments;
      if is_heap (Program_facts.result_kind facts binding) then begin
        let n = fresh st flag_result in
        st.results <- (n, callee) :: st.results;
        Some n
      end
      else None
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; position; _ } ->
      st.near <- Some position;
      List.iter
        (function
          | Single a -> ignore (value st u a); direct st a Use_printed ~callee:0 ~number:0 ~is_top_target:false
          | Spread (_, p) -> refused_form (Printf.sprintf "a spread (line %d)" p.line))
        arguments;
      None
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single pushed ]; position; _ }
    when (match Node_kinds.natural facts receiver with Some (Array_boxed _) -> true | _ -> false) ->
      st.near <- Some position;
      let r = Option.get (value st u receiver) in
      (match value st u pushed with Some v -> stored st v r ~key:"" | None -> ());
      direct st pushed Use_stored ~callee:0 ~number:0 ~is_top_target:false;
      union st r (site st u Grown ~position:(Some position) e ~keys:[]);
      None
  | Call { callee = Member { receiver; key = "join"; _ }; arguments = [ Single separator ]; position; _ } ->
      ignore (value st u receiver);
      ignore (value st u separator);
      Some (site st u Joined ~position:(Some position) e ~keys:[])
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments; position; _ }
    when Node_kinds.natural facts receiver = Some Value_kind.Text_boxed ->
      ignore (value st u receiver);
      List.iter (function Single a -> ignore (value st u a) | Spread _ -> ()) arguments;
      Some (site st u Sliced ~position:(Some position) e ~keys:[])
  (* The calls that keep nothing and make no heap value: Math's, the
     conversions, Number, indexOfFrom, a string's reads. *)
  | Call { callee = (Member { receiver = Name ("Math", Global _, _); _ } | Name (_, (Global _ | Undeclared), _)); arguments; _ }
  | Call { callee = Member { key = "charCodeAt" | "indexOf" | "includes"; _ }; arguments; _ } ->
      (match e with Call { callee = Member { receiver; _ }; _ } -> ignore (value st u receiver) | _ -> ());
      List.iter
        (function
          | Single a -> ignore (value st u a); direct st a (Use_argument { known = false }) ~callee:0 ~number:0 ~is_top_target:false
          | Spread _ -> ())
        arguments;
      if is_heap_value facts e then Some (fresh st (flag_result lor flag_unknown)) else None
  (* Off the allow-list: every heap argument is marked. None reaches it
     today (Lower_refusals refuses every other call). *)
  | Call { arguments; _ } ->
      List.iter (function Single a -> Option.iter (fun v -> mark st v flag_unknown) (value st u a) | Spread _ -> ()) arguments;
      if is_heap_value facts e then Some (fresh st (flag_result lor flag_unknown)) else None
  | Optional_member _ | Optional_index _ | Optional_call _ | Chain _ -> refused_form "an optional form"
  | Function f -> refused_form (Printf.sprintf "a function value (line %d)" f.position.line)
  | Destructure (_, _, p) -> refused_form (Printf.sprintf "a destructuring (line %d)" p.line)
  | New (_, _, p) -> refused_form (Printf.sprintf "`new` (line %d)" p.line)
  | Instance _ -> refused_form "a class instance"
  | Instance_of (_, _, _, p) -> refused_form (Printf.sprintf "`instanceof` (line %d)" p.line)

let rec statement st u (s : statement) =
  match s with
  | Expression e -> ignore (value st u e)
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, position)), Some init -> (
              st.near <- Some position;
              let v = value st u init in
              direct st init Use_bound ~callee:0 ~number:0 ~is_top_target:(u = 0 && Program_facts.Binding_table.mem st.facts.top_level binding);
              match binding_node st u binding, v with Some x, Some v -> union st x v | _ -> ())
          | _ -> refused_form (Printf.sprintf "a declaration that binds no one name (line %d)" d.position.line))
        declarators
  | Function_declaration { definition; _ } ->
      if u <> 0 then refused_form (Printf.sprintf "a function declared inside a function (line %d)" definition.position.line)
  | If (test, yes, no) -> ignore (value st u test); statement st u yes; statement st u no
  | While { test; body; _ } -> ignore (value st u test); statement st u body
  | For { init; test; update; body; _ } ->
      statement st u init;
      Option.iter (fun e -> ignore (value st u e)) test;
      Option.iter (fun e -> ignore (value st u e)) update;
      statement st u body
  | For_of { pattern = Leaf (To_name (_, Local { binding; _ }, position)); iterable; body; position = at; _ } ->
      st.near <- Some position;
      let r = value st u iterable in
      (* The loop holds its iterable, hidden, whatever its name holds later. *)
      Option.iter (fun r -> st.iterations <- (at, r) :: st.iterations) r;
      (match r, binding_node st u binding with
       | Some r, Some x -> union st x (if Node_kinds.natural st.facts iterable = Some Value_kind.Text_boxed then r else contents_class st r ~key:"")
       | _ -> ());
      statement st u body
  | For_of { position; _ } -> refused_form (Printf.sprintf "a for-of into a pattern (line %d)" position.line)
  | Block_statement { statements; _ } -> List.iter (statement st u) statements
  | Return Undefined -> ()
  | Return e ->
      (match value st u e with Some n -> returned st u n | None -> ());
      direct st e Use_returned ~callee:0 ~number:0 ~is_top_target:false
  | Break _ | Continue _ | Empty -> ()
  | Switch { discriminant; cases; _ } ->
      ignore (value st u discriminant);
      List.iter
        (fun (case : case) ->
          Option.iter (fun e -> ignore (value st u e)) case.test;
          List.iter (statement st u) case.statements)
        cases
  | Throw (_, p) -> refused_form (Printf.sprintf "throw (line %d)" p.line)
  | Try _ -> refused_form "try"
  | Labelled _ -> refused_form "a label on a statement that is not a loop"

(* Step 2: each class's fate flows down to its contents, to a fixed
   point; a class's flags only grow, so each is queued a bounded number of
   times. *)
let flowed_down st =
  let work = Queue.create () in
  for n = 0 to st.parent.length - 1 do if find st n = n then Queue.add n work done;
  while not (Queue.is_empty work) do
    let r = Queue.pop work in
    List.iter (fun (_, c) ->
      let c = find st c in
      let f = st.flags.items.(r) in
      let down =
        f land (flag_returned lor flag_into_heap lor flag_into_global lor flag_unknown lor flag_kept_inside)
        lor (if f land flag_top <> 0 then flag_into_global else 0)
        lor (if f land (flag_parameter lor flag_result) <> 0 then flag_into_heap else 0)
      in
      let before = st.flags.items.(c) in
      if before lor down <> before then begin
        st.flags.items.(c) <- before lor down;
        Queue.add c work
      end)
      st.fields.(r)
  done

(* ---- Summaries: Tarjan's components, callee first. ---- *)

(* The components, each a list of units, callees' before their callers'
   (Tarjan's order), without recursion. *)
let components (units : unit_facts array) =
  let count = Array.length units in
  let index = Array.make count (-1) and low = Array.make count 0 and on_stack = Array.make count false in
  let stack = ref [] and next = ref 0 and found = ref [] in
  for root = 0 to count - 1 do
    if index.(root) < 0 then begin
      (* Each frame: a unit and the callees still to visit. *)
      let frames = ref [ (root, ref units.(root).unit_callees) ] in
      index.(root) <- !next; low.(root) <- !next; incr next;
      stack := root :: !stack; on_stack.(root) <- true;
      while !frames <> [] do
        match !frames with
        | [] -> ()
        | (v, rest) :: outer -> (
            match !rest with
            | w :: more ->
                rest := more;
                if index.(w) < 0 then begin
                  index.(w) <- !next; low.(w) <- !next; incr next;
                  stack := w :: !stack; on_stack.(w) <- true;
                  frames := (w, ref units.(w).unit_callees) :: !frames
                end
                else if on_stack.(w) then low.(v) <- min low.(v) index.(w)
            | [] ->
                frames := outer;
                (match outer with (parent, _) :: _ -> low.(parent) <- min low.(parent) low.(v) | [] -> ());
                if low.(v) = index.(v) then begin
                  let rec pop component =
                    match !stack with
                    | w :: below ->
                        stack := below; on_stack.(w) <- false;
                        if w = v then w :: component else pop (w :: component)
                    | [] -> component
                  in
                  found := pop [] :: !found
                end)
      done
    end
  done;
  List.rev !found

type holder = Named of Binding.t | Iterated of Lexer.source_position

(* Step 2b: a callee that links two of its parameters (`c.push(o)` puts
   o's value in c's items) links its caller's arguments the same way: at
   each call, the caller's classes along each pair of linked paths are
   joined, made where the caller has none. Callee first over the
   components; inside one, rounds until no join is new (each join merges
   two classes, so the rounds are bounded). A link is found from each
   parameter's field closure: a class two parameters' closures reach
   links the first path to it with each other one. *)
let linked st =
  let units = st.units in
  let calls = Hashtbl.create 64 in  (* a callee's calls: (call, caller), each once *)
  let seen_calls = Hashtbl.create 64 in
  let arguments = Hashtbl.create 64 in  (* (call, number): the argument's node *)
  for e = 0 to st.edge_from.length - 1 do
    let call = st.edge_call.items.(e) in
    if not (Hashtbl.mem seen_calls call) then begin
      Hashtbl.replace seen_calls call ();
      Hashtbl.add calls st.edge_callee.items.(e) (call, st.edge_caller.items.(e))
    end;
    Hashtbl.replace arguments (call, st.edge_number.items.(e)) st.edge_from.items.(e)
  done;
  let links u =
    let first = Hashtbl.create 16 in
    let found = ref [] in
    Array.iteri
      (fun number node ->
        match node with
        | None -> ()
        | Some n ->
            let seen = Hashtbl.create 8 in
            let pending = Queue.create () in
            Queue.add (find st n, []) pending;
            while not (Queue.is_empty pending) do
              let r, path = Queue.pop pending in
              if not (Hashtbl.mem seen r) then begin
                Hashtbl.replace seen r ();
                (match Hashtbl.find_opt first r with
                 | Some (i, p) when i <> number -> found := (i, p, number, List.rev path) :: !found
                 | Some _ -> ()
                 | None -> Hashtbl.replace first r (number, List.rev path));
                List.iter (fun (key, c) -> Queue.add (find st c, key :: path) pending) st.fields.(r)
              end
            done)
      units.(u).parameter_nodes;
    !found
  in
  let made_along n path = List.fold_left (fun at key -> contents_class st at ~key) n path in
  List.iter
    (fun component ->
      let again = ref true in
      while !again do
        again := false;
        List.iter
          (fun u ->
            List.iter
              (fun (i, p, j, q) ->
                List.iter
                  (fun (call, caller) ->
                    match Hashtbl.find_opt arguments (call, i), Hashtbl.find_opt arguments (call, j) with
                    | Some a, Some b ->
                        let x = made_along a p and y = made_along b q in
                        if find st x <> find st y then begin
                          union st x y;
                          if List.mem caller component then again := true
                        end
                    | _ -> ())
                  (Hashtbl.find_all calls u))
              (links u))
          component
      done)
    (components units)

type t = {
  all : site array;
  at_place : (int * int, int) Hashtbl.t;
  at_object : int Physical.t;
  site_roots : int array;  (* each site's class *)
  members : (int, Binding.t) Hashtbl.t;  (* a class's bindings, each a binding (find_all) *)
  parents : (int, int) Hashtbl.t;  (* a class's containers: the classes with a field holding it (find_all) *)
  iterated : (int, Lexer.source_position) Hashtbl.t;  (* a class's for-ofs iterating it (find_all) *)
  kept_parameters : (string, bool array) Hashtbl.t;
  called : (string, string list) Hashtbl.t;
}

let push_table table key x = Hashtbl.replace table key (x :: Option.value ~default:[] (Hashtbl.find_opt table key))
let table_list table key = Option.value ~default:[] (Hashtbl.find_opt table key)

let of_program (read : Kava_program.read) (facts : Program_facts.t) : t =
  let functions = Array.of_list facts.function_order in
  let units =
    Array.init (Array.length functions + 1) (fun i ->
        if i = 0 then { name = "_start"; parameter_nodes = [||]; unit_callees = []; returns = [] }
        else
          let f = functions.(i - 1) in
          { name = f.definition.name; parameter_nodes = Array.make (List.length f.definition.parameters.names) None; unit_callees = []; returns = [] })
  in
  let function_units = Program_facts.Binding_table.create 16 in
  Program_facts.Binding_table.iter (fun binding (order, _) -> Program_facts.Binding_table.replace function_units binding (order + 1)) facts.functions;
  let found = read.typed.ruled.owned.found in
  let st =
    { facts; parent = Ints.create (); size = Ints.create (); flags = Ints.create (); fields = Array.make 64 []; units; function_units;
      bindings = Hashtbl.create 256; read_by_functions = Program_facts.Binding_table.create 16; made = []; made_count = 0;
      positioned = Hashtbl.create 256; objects = Physical.create 64;
      edge_from = Ints.create (); edge_caller = Ints.create (); edge_callee = Ints.create (); edge_number = Ints.create (); edge_call = Ints.create ();
      results = []; near = None; lent = Program_facts.Binding_table.create 8; owned = Program_facts.Binding_table.create 8;
      handovers = Hashtbl.create 16; met = Hashtbl.create 16; lent_arguments = []; iterations = [] }
  in
  List.iter
    (fun (h : Ownership_facts.held) ->
      match h.mode with
      | Lent | In_out -> Program_facts.Binding_table.replace st.lent h.binding ()
      | Owned | Owned_const -> Program_facts.Binding_table.replace st.owned h.binding ())
    found.held;
  List.iter (fun (h : Ownership_facts.handover) -> Hashtbl.replace st.handovers (Binding.to_int h.binding, h.at.offset) h) found.handovers;
  (* Step 1 and 2: the functions, then `_start`. *)
  Array.iteri
    (fun i (f : Program_facts.top_function) ->
      let u = i + 1 in
      st.near <- Some f.definition.position;
      List.iteri
        (fun number _ ->
          match binding_node st u (Binding.nth f.definition.base number) with
          | Some n -> mark st n flag_parameter; units.(u).parameter_nodes.(number) <- Some n
          | None -> ())
        f.definition.parameters.names;
      List.iter (statement st u) f.definition.statements)
    functions;
  st.near <- None;
  List.iter (statement st 0) read.compilers_tree.statements;
  (* kava's handovers, each met by the walk at its place. *)
  Hashtbl.iter
    (fun key (h : Ownership_facts.handover) ->
      if not (Hashtbl.mem st.met key) then
        match h.into with
        | Thrown | Unpacked | Captured -> refused_form (Printf.sprintf "the handover of `%s` (line %d)" h.name h.at.line)
        | Own_argument { callee = None; _ } | Returned | Stored | Bound _ | Printed | Own_argument _ ->
            kava_fault (Printf.sprintf "the handover of `%s` at line %d, which the walk never met" h.name h.at.line))
    st.handovers;
  (* An owned value handed to a call of no known function: kept, as far as
     this knows. *)
  Hashtbl.iter
    (fun (binding, offset) (h : Ownership_facts.handover) ->
      ignore offset;
      match h.into with
      | Own_argument { callee = None; _ } ->
          Hashtbl.iter (fun (_, b) (n, _) -> if b = binding then mark st n flag_unknown) st.bindings
      | _ -> ())
    st.handovers;
  flowed_down st;
  linked st;
  flowed_down st;
  (* Step 3. *)
  let edges = st.edge_from.length in
  let edge_root e = find st st.edge_from.items.(e) in
  let parameter_root u number = Option.map (find st) units.(u).parameter_nodes.(number) in
  let edges_into = Hashtbl.create 64 in
  for e = edges - 1 downto 0 do push_table edges_into (st.edge_callee.items.(e), st.edge_number.items.(e)) e done;
  let edges_by_caller = Hashtbl.create 64 in
  for e = edges - 1 downto 0 do push_table edges_by_caller st.edge_caller.items.(e) e done;
  let edges_out = Hashtbl.create 64 in
  for e = edges - 1 downto 0 do push_table edges_out (edge_root e) e done;
  let root_parameters = Hashtbl.create 64 in
  Array.iteri
    (fun u (facts : unit_facts) ->
      Array.iteri (fun number node -> Option.iter (fun n -> push_table root_parameters (find st n) (u, number)) node) facts.parameter_nodes)
    units;
  let nodes = st.parent.length in
  (* Origins: a parameter's, a call result's or a top-level binding's
     class holds a value its function didn't make. A class two origins'
     field closures reach is shared (`b.push(a[0])` shares a's items with
     b's), and so is everything below it: each class is visited at most
     twice. *)
  let origin = Array.make nodes (-1) and shared = Array.make nodes false in
  let spread = Queue.create () in
  let seed r o = Queue.add (r, o) spread in
  let next_origin = ref 0 in
  let fresh_origin () = incr next_origin; !next_origin in
  Array.iter (fun (f : unit_facts) -> Array.iter (fun node -> Option.iter (fun n -> seed (find st n) (fresh_origin ())) node) f.parameter_nodes) units;
  List.iter (fun (n, _) -> seed (find st n) (fresh_origin ())) st.results;
  Hashtbl.iter (fun _ (n, _) -> let r = find st n in if st.flags.items.(r) land flag_top <> 0 then seed r (fresh_origin ())) st.bindings;
  while not (Queue.is_empty spread) do
    let r, o = Queue.pop spread in
    let below o = List.iter (fun (_, c) -> Queue.add (find st c, o) spread) st.fields.(r) in
    if shared.(r) then ()
    else if o = -2 || (origin.(r) >= 0 && origin.(r) <> o) then begin shared.(r) <- true; below (-2) end
    else if origin.(r) < 0 then begin origin.(r) <- o; below o end
  done;
  (* Each parameter's field closure: each class below it once, with the
     first path of field keys that reaches it. *)
  let closures = Hashtbl.create 64 and reverse = Hashtbl.create 256 in
  Array.iteri
    (fun u (f : unit_facts) ->
      Array.iteri
        (fun number node ->
          match node with
          | None -> ()
          | Some n ->
              let seen = Hashtbl.create 8 in
              let found = ref [] in
              let pending = Queue.create () in
              Queue.add (find st n, []) pending;
              while not (Queue.is_empty pending) do
                let r, path = Queue.pop pending in
                if not (Hashtbl.mem seen r) then begin
                  Hashtbl.replace seen r ();
                  found := (r, List.rev path) :: !found;
                  push_table reverse r (u, number, List.rev path);
                  List.iter (fun (key, c) -> Queue.add (find st c, key :: path) pending) st.fields.(r)
                end
              done;
              Hashtbl.replace closures (u, number) (List.rev !found))
        f.parameter_nodes)
    units;
  (* A parameter's summary: the paths below it (the empty path, the
     parameter itself) whose class its function keeps, each with whether
     a global holds it. A `lent` or `inout` parameter itself is never kept
     (kava's proof); what its function copies out of it is derived. *)
  let summary = Hashtbl.create 64 and summed = Hashtbl.create 64 in
  let keepers = Hashtbl.create 64 in
  let is_lent_parameter u number : bool =
    u > 0 && Program_facts.Binding_table.mem st.lent (Binding.nth functions.(u - 1).definition.base number)
  in
  let is_escaping r : bool =
    st.flags.items.(r) land (flag_returned lor flag_top lor flag_into_global lor flag_unknown lor flag_kept_inside) <> 0
    || Hashtbl.mem keepers r || shared.(r)
  in
  let is_global r : bool = st.flags.items.(r) land (flag_top lor flag_into_global) <> 0 in
  let work = Queue.create () in
  let add u number path ~global =
    if not (path = [] && is_lent_parameter u number) then
      match Hashtbl.find_opt summed (u, number, path) with
      | Some was_global when was_global || not global -> ()
      | _ ->
          Hashtbl.replace summed (u, number, path) global;
          push_table summary (u, number) (path, global);
          Queue.add (u, number, path, global) work
  in
  (* The caller's class below argument [e] along [path], when it has one. *)
  let followed e path =
    List.fold_left
      (fun at key -> match at with Some r -> Option.map (find st) (List.assoc_opt key st.fields.(r)) | None -> None)
      (Some (edge_root e)) path
  in
  (* A caller's class kept by a callee, and everything below it: each class
     marked once (twice, when a global's mark comes later), each mark a
     change to its function's parameters' summaries. *)
  let kept_down d0 ~callee ~number ~global =
    let below = ref [ d0 ] in
    while !below <> [] do
      match !below with
      | [] -> ()
      | d :: rest ->
          below := rest;
          let wanted = flag_kept_inside lor (if global then flag_into_global else 0) in
          if st.flags.items.(d) land wanted <> wanted then begin
            st.flags.items.(d) <- st.flags.items.(d) lor wanted;
            push_table keepers d (callee, number);
            List.iter (fun (u, i, path) -> add u i path ~global:(is_global d)) (table_list reverse d);
            below := List.rev_append (List.rev_map (fun (_, c) -> find st c) st.fields.(d)) !below
          end
    done
  in
  let applied e (path, global) =
    match followed e path with
    | Some d -> kept_down d ~callee:st.edge_callee.items.(e) ~number:st.edge_number.items.(e) ~global
    | None -> ()
  in
  List.iter
    (fun component ->
      let inside = Hashtbl.create 8 in
      List.iter (fun u -> Hashtbl.replace inside u ()) component;
      (* Arguments to callees already summed up. *)
      List.iter
        (fun u ->
          List.iter
            (fun e ->
              let callee = st.edge_callee.items.(e) in
              if not (Hashtbl.mem inside callee) then List.iter (applied e) (table_list summary (callee, st.edge_number.items.(e))))
            (table_list edges_by_caller u))
        component;
      (* What the walk marked in each parameter's closure. *)
      List.iter
        (fun u ->
          Array.iteri
            (fun number _ ->
              List.iter (fun (r, path) -> if is_escaping r then add u number path ~global:(is_global r)) (table_list closures (u, number)))
            units.(u).parameter_nodes)
        component;
      while not (Queue.is_empty work) do
        let u, number, path, global = Queue.pop work in
        List.iter (fun e -> if Hashtbl.mem inside st.edge_caller.items.(e) then applied e (path, global)) (table_list edges_into (u, number))
      done)
    (components units);
  let kept = Array.mapi (fun u (f : unit_facts) -> Array.init (Array.length f.parameter_nodes) (fun i -> Hashtbl.mem summed (u, i, []))) units in
  (* A lent name passed to a parameter its callee keeps. *)
  List.iter
    (fun (binding, callee, number) ->
      if kept.(callee).(number) then
        kava_fault (Printf.sprintf "a lent value (binding %d) passed to %s's parameter %d, which keeps it" (Binding.to_int binding) units.(callee).name number))
    st.lent_arguments;
  (* Step 4: globals. *)
  let nodes = st.parent.length in
  let unit_node u = nodes + u in
  let returning_units = Hashtbl.create 64 in
  Array.iteri (fun u (f : unit_facts) -> List.iter (fun n -> push_table returning_units (find st n) u) f.returns) units;
  let call_results = Hashtbl.create 64 in
  List.iter (fun (n, callee) -> push_table call_results callee (find st n)) st.results;
  (* A class is reached as a global's value itself (down an argument to
     its parameter, or a call's result) or as something kept inside one
     (seeded, or held in a reached class's field). Only the second goes up
     to the arguments a parameter in it was given: a parameter that is a
     global's value because one caller passed a global says nothing of
     another caller's argument, but a parameter stored into a global's
     value puts every caller's argument there. *)
  let reached = Array.make (nodes + Array.length units) false in
  let inside = Array.make (nodes + Array.length units) false in
  let queue = Queue.create () in
  let reach n ~is_inside =
    if not reached.(n) || (is_inside && not inside.(n)) then begin
      reached.(n) <- true;
      if is_inside then inside.(n) <- true;
      Queue.add n queue
    end
  in
  for n = 0 to nodes - 1 do
    if find st n = n && st.flags.items.(n) land (flag_top lor flag_into_global) <> 0 then reach n ~is_inside:true
  done;
  while not (Queue.is_empty queue) do
    let n = Queue.pop queue in
    if n >= nodes then List.iter (fun r -> reach r ~is_inside:false) (table_list call_results (n - nodes))
    else begin
      List.iter (fun u -> reach (unit_node u) ~is_inside:false) (table_list returning_units n);
      List.iter (fun (_, c) -> reach (find st c) ~is_inside:true) st.fields.(n);
      List.iter
        (fun e -> match parameter_root st.edge_callee.items.(e) st.edge_number.items.(e) with Some r -> reach r ~is_inside:false | None -> ())
        (table_list edges_out n);
      if inside.(n) then
        List.iter
          (fun (u, number) -> List.iter (fun e -> reach (edge_root e) ~is_inside:true) (table_list edges_into (u, number)))
          (table_list root_parameters n)
    end
  done;
  (* Step 5: outcomes. *)
  let made = Array.of_list (List.rev st.made) in
  let all =
    Array.map
      (fun m ->
        let root = find st m.made_node in
        let flags = st.flags.items.(root) in
        let has flag : bool = flags land flag <> 0 in
        let by =
          List.sort_uniq compare (table_list keepers root)
          |> List.rev_map (fun (callee, number) -> Kept_by_callee { callee = units.(callee).name; number })
          |> List.rev
        in
        let unknown = if has flag_unknown then [ Unknown_call ] else [] in
        let heap = if has flag_into_heap || (m.made_form = Grown && has (flag_parameter lor flag_result)) then [ Into_heap ] else [] in
        let global_value = if reached.(root) && not (has flag_top || has flag_into_global) then [ Into_global_value ] else [] in
        let global = if has flag_top || has flag_into_global then [ Into_global ] else [] in
        let returned = if has flag_returned then [ Returned ] else [] in
        let reasons = List.fold_left (fun tail part -> Long_lists.append part tail) [] [ Long_lists.append by unknown; heap; global_value; global; returned ] in
        let outcome = if reasons <> [] then Escapes reasons else if Hashtbl.mem edges_out root then Passed_down else Local in
        { form = m.made_form; owner = units.(m.made_unit).name; position = m.made_position; near = m.made_near; keys = m.made_keys; outcome })
      made
  in
  let members = Hashtbl.create 256 in
  Hashtbl.iter (fun _ (n, binding) -> Hashtbl.add members (find st n) binding) st.bindings;
  let parents = Hashtbl.create 256 in
  for n = 0 to st.parent.length - 1 do
    if find st n = n then List.iter (fun (_, c) -> Hashtbl.add parents (find st c) n) st.fields.(n)
  done;
  let iterated = Hashtbl.create 16 in
  List.iter (fun (at, r) -> Hashtbl.add iterated (find st r) at) st.iterations;
  let site_roots = Array.map (fun m -> find st m.made_node) made in
  let kept_parameters = Hashtbl.create 16 in
  Array.iteri (fun u (f : unit_facts) -> Hashtbl.replace kept_parameters f.name kept.(u)) units;
  let called = Hashtbl.create 16 in
  Array.iter (fun (f : unit_facts) -> Hashtbl.replace called f.name (List.rev_map (fun c -> units.(c).name) f.unit_callees)) units;
  { all; at_place = st.positioned; at_object = st.objects; site_roots; members; parents; iterated; kept_parameters; called }

(* ---- Queries. ---- *)

let site_number t (e : expression) =
  let at form (p : Lexer.source_position) = Hashtbl.find_opt t.at_place (form_number form, p.offset) in
  match e with
  | Object_lit _ -> Physical.find_opt t.at_object e
  | Array_lit (_, p) -> at Array_literal p
  | Template (_, _ :: _, p :: _) -> at Templated p
  | Template (_, _, _) -> Physical.find_opt t.at_object e
  | Binary { position; _ } -> at Text_joined position
  | Assign { position; _ } -> at Text_appended position
  | Call { callee = Member { key = "push"; _ }; position; _ } -> at Grown position
  | Call { callee = Member { key = "join"; _ }; position; _ } -> at Joined position
  | Call { callee = Member { key = "slice"; _ }; position; _ } -> at Sliced position
  | _ -> None

let site_at t e = Option.map (fun n -> t.all.(n)) (site_number t e)
let site_index = site_number
let sites t = Array.to_list t.all

let kept t name number =
  match Hashtbl.find_opt t.kept_parameters name with
  | Some k when number >= 0 && number < Array.length k -> k.(number)
  | _ -> invalid_arg (Printf.sprintf "Escapes.kept: no parameter %d of `%s`" number name)

let callees t name = table_list t.called name
(* Every holder that may reach [e]'s site's value: a binding of its class
   or of any class holding it, field by field (its containers, theirs,
   and on up), and a for-of iterating one of those. The one question L3's
   frees may ask. *)
let holders t e =
  match site_number t e with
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

let outcome_text = function
  | Local -> "local"
  | Passed_down -> "passed down"
  | Escapes reasons -> "escapes: " ^ String.concat ", " (List.rev (List.rev_map reason_text reasons))

let place_text (s : site) =
  match s.position, s.near with
  | Some p, _ -> Printf.sprintf "%d:%d" p.line p.column
  | None, Some p -> Printf.sprintf "{%s} near %d:%d" (String.concat ", " s.keys) p.line p.column
  | None, None -> Printf.sprintf "{%s}" (String.concat ", " s.keys)

let dump t =
  let b = Buffer.create 4096 in
  Array.iter (fun s -> Buffer.add_string b (Printf.sprintf "%s %s %s -> %s\n" s.owner (form_text s.form) (place_text s) (outcome_text s.outcome))) t.all;
  Buffer.contents b
