(* Where the lowering counts strings (the string-counts design, scratch
   string-rc/design.md; Frees_runtime's counts): facts only, one entry
   (of_program), which Lower reads, as it reads Escapes and Liveness. A
   heap string's holders are counted: a record's field, an array's item, a
   Map's or a Set's key or value, a global, a site's slot (Escapes' frees),
   a Holding local, and a temporary in transit. Every other reference
   borrows.

   The one algorithm is the drop analysis, a borrow inference: a DROP POINT
   is where a counted holder lets a string go that another name may have
   read from the heap: an overwrite of a string field or item, a Map's set
   over a string value or a delete, a global's new value, a container's
   release at a statement's end (a slot's block site that may hold
   strings), an owner's release. drops(f) is whether f, or any function it
   calls, has one (callee-first, to a fixed point). A local's own drops
   (a Holding local's new value, its scope's end) and a temporary's drop
   are no drop points: each lets go only the unit it holds.

   A string local is Borrowed (it counts nothing) when every value given
   to it is stable: a constant; a parameter or another Borrowed local; a
   new string whose site keeps a slot (the slot holds it, and today's frees
   prove the slot outlives its use) or is made in a proved loop's pass (the
   pass holds it); or a read of a field, an item, a key or a value when its
   function's drops(f) is false. Any other makes it Holding: it takes a
   unit at each new value, drops its old one, and drops at its scope's end.
   A parameter is borrowed from its caller; one given an unstable value is
   Holding from its function's entry (it takes a unit there).

   Each string node gets ONE action, by its value and its place:
   - its value: Owned (a call's answer; a new string whose site keeps no
     slot; a conditional with an Owned arm) or borrowed;
   - its place: one that takes a unit (a field or an item stored, an
     array's or an object's literal, push, a Holding local, a global, a
     return); a use (an operand, printed, compared, a key looked up); an
     argument of a program function; a hold (a string for-of's iterable, a
     switch's discriminant, which outlive their statement).
   Take: Owned moves (Nothing), else Share (a constant needs none). Use:
   Owned is Drop_after (dropped at its statement's end), else Nothing. An
   argument also borrows, but a heap read given to a callee whose drops is
   true is Share_drop_after. Hold: Owned is Held (dropped at its scope's
   end), a heap read under drops Share_held. A conditional of an Owned arm
   is Owned: its borrowed arms Share inside the arm, and Lower writes it as
   a branch, never a select.

   Moved from wasm's lowering into lowering_facts (the x86 X3 design's
   step 9): what it asked of wasm's modules is a parameter each backend
   answers (in_reset_pass, scalar_replaced, answers, is_constant_text).
   BACKENDS' OBLIGATIONS (the one list: wasm's Lower and x86's Walk each
   carry out exactly these; Steve 12-18: facts next to obligations). The
   facts above hold only if every backend:
   1. carries out each string node's action (action) where the node's
      value is made, and changes a holder count nowhere else;
   2. drops a statement's temporaries (Drop_after, Share_drop_after) at
      the end of each part parts(s) names, in the order it runs them: an
      expression statement's expression, a declaration, a test, an update,
      a returned value (before the releases of 4), a for-of's iterable, a
      switch's discriminant and each case's test; and no drop meets a
      string its path never made, where a part some paths skip (a
      conditional's arm, a logical's right side) made one: each backend's
      own encoding (x86 drops the part's at its end, its region; wasm's
      locals start at 0, are zeroed once dropped, and a drop skips 0);
   3. holds each Held and Share_held value, and each Holding local, in its
      scope (a block, a function, an inlined copy, a for with its init, a
      for-of's trip, a switch and each of its cases), dropped at the
      scope's falling end;
   4. on every way out (break, continue, return, a copy's return) drops
      what each scope it leaves holds, no scope it stays in;
   5. writes a counted name (is_counted_name: a Holding local, a global)
      with the old string dropped after the new took its unit, and a
      string item stored over an old one likewise; a Holding parameter
      takes its unit at its function's entry (a copy's too: a Fresh one);
   6. writes an Owned conditional (is_owned_conditional) as a branch, never
      a select; carries out a counted name's append_plan as planned, the
      old held while the right side runs (old_held, is_target_read_held);
   7. drops each string it makes itself (an integer's or a number's text, a
      join's own operand) once used, never giving it a node's action;
   8. refuses what these facts don't read: a form Facts_refusal names, and
      a string assignment used as a value (String_counts reads a
      statement's own assignment alone: one inside an expression has no
      action and gives its name no value);
   9. releases a slot exactly at is_slotted_site's points (each return of
      its function and the end of the statement the rule names, no earlier
      and no later), since a local is Borrowed when its value's site keeps
      a slot; a backend that keeps no slots (keeps_slots false: x86) has no
      site slotted, so every new string is Owned and its count alone frees
      it;
   10. never counts or frees a constant (a text in the read-only image,
      is_constant_text), and frees a growth's old items block in the growth
      itself, never by a fact.
   Answering in_reset_pass false makes more strings Owned, which costs
   counts only. *)

open Ast

module B = Program_facts.Binding_table

module Nodes = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type mode = Borrowed | Holding

type action = Nothing | Share | Drop_after | Share_drop_after | Held | Share_held

(* What a string node's value is: a constant; stable (borrowed, safe to
   keep in a Borrowed local); a Holding local's (borrowed, safe for a use
   or an argument, but a local given it holds its own unit); a heap read
   (borrowed, stable only where nothing drops); Owned. *)
type value = Static | Stable | Local_held | Heap_read | Owned

(* Where a node's value goes. *)
type place = Take | Use | Argument of string | Hold | Inert | Arm_share

(* How a counted name's append is written (String_counts' one decision,
   which Lower and Frees_runtime only carry out): [in_place], by append
   with the name's own string as its site, in place when the runtime finds
   the block on the heap and its count 0 (Roc's rule; whether a string is a
   constant is the runtime's half of the test); else joined into a new
   string, the old one dropped, and [old_held] when the old one takes a unit
   while the right side runs (a global whose right side may drop it). *)
type append_plan = { in_place : bool; old_held : bool }

type t = {
  counting : bool;
  actions : action Nodes.t;
  holding : unit B.t;
  owned_conditionals : unit Nodes.t;
  site_kinds : (int, Value_kind.t) Hashtbl.t;  (* a slotted array's or object's site: its kind *)
  drops : (string, bool) Hashtbl.t;
  mutable needs_plans : bool;  (* a slotted array or object site may hold strings *)
  taken : (int, unit) Hashtbl.t;  (* a string site whose value a store takes at once: it keeps no slot *)
  slot_borrowed : (int, unit) Hashtbl.t;  (* a string site whose value a Borrowed local may name: its slot keeps it until a release *)
  under_risk : unit Nodes.t;  (* a node of an expression that may drop a string while it runs (a dropping call, a drop point) *)
  appends : append_plan Nodes.t;  (* a counted name's append, by its statement's expression: how Lower writes it *)
  counted_names : unit B.t;  (* a binding whose values take a unit (bound's Take): a Holding local or a global *)
  held_reads : unit Nodes.t;  (* a compound assignment whose implicit read of its target takes a unit while its right side runs *)
}

let none =
  { counting = false; actions = Nodes.create 1; holding = B.create 1; owned_conditionals = Nodes.create 1; site_kinds = Hashtbl.create 1;
    drops = Hashtbl.create 1; needs_plans = false; taken = Hashtbl.create 1; slot_borrowed = Hashtbl.create 1; under_risk = Nodes.create 1;
    appends = Nodes.create 1; held_reads = Nodes.create 1; counted_names = B.create 1 }

(* Whether site [n] keeps a slot in its function (its newest value in a
   local, released at each return and at a statement's end): Escapes'
   Local or Passed_down, but a push's growth, a site in a proved loop (its
   pass's reset hands it back), a replaced literal and a block an owner
   holds. The one home of the rule, for Lower's slots and for this. *)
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

(* Whether a block of [kind] holds strings in its own slots: a string[]'s
   items, a record's string field (a Map's or a Set's are its texts word's). *)
let holds_texts (kind : Value_kind.t) =
  match kind with
  | Array Kava_types.Text -> true
  | Object fields -> List.exists (fun (_, shape) -> shape = Kava_types.Text) fields
  | Map (k, v) -> k = Kava_types.Text || v = Kava_types.Text
  | Set k -> k = Kava_types.Text
  | Number | Integer | Boolean | Text | Array _ -> false

let is_block_kind (kind : Value_kind.t option) : bool =
  match kind with Some (Array _ | Object _ | Map _ | Set _) -> true | _ -> false

(* A function as the walk meets it. *)
type fn = { name : string; is_start : bool; statements : statement list; parameters : Binding.t list }

type source = Value of expression | Fresh_character | Heap_item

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
  given : (Binding.t * source * string) list ref;  (* each value given to a string local: the local, its value, its function *)
  locals : unit B.t;  (* every string local and parameter met *)
  called : (string, string list) Hashtbl.t;
  dropping : (string, unit) Hashtbl.t;  (* a function with a drop point of its own *)
  appends : (fn * expression * Binding.t * expression) list ref;  (* each `s += x` or `s = s + x` on a string name: its function, its statement's expression, s and x *)
}

(* A node's kind (Node_kinds), but a call typing keeps no shape for (a
   void call, console.log, a method answering nothing), which has none. *)
let kind w (e : expression) =
  match e with
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem w.facts.functions binding -> Program_facts.result_kind w.facts binding
  | Call { position; _ }
    when w.facts.is_judged && not (Typing_facts.Site_map.mem { operation = Call; position } w.facts.typing.operation_shapes)
         && Global_conversions.called e = None -> None
  | _ -> Node_kinds.natural w.facts e
let is_text w e : bool = kind w e = Some Value_kind.Text
(* What a store writes: a field's or an item's kind, read off its
   receiver's type (an assignment's own kind may be none, as `o.k += x`'s
   is), else the node's own. *)
let stored_kind w (e : expression) =
  match e with
  | Assign { target = To_member (receiver, key); _ } -> (
      match kind w receiver with
      | Some (Value_kind.Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape
      | _ -> kind w e)
  | Assign { target = To_index { receiver; _ }; _ } -> (
      match kind w receiver with Some (Value_kind.Array item) -> Value_kind.of_shape item | _ -> kind w e)
  | _ -> kind w e

let is_text_store w e : bool = stored_kind w e = Some Value_kind.Text

let is_text_binding w binding : bool = Program_facts.binding_kind w.facts binding = Some Value_kind.Text

let is_global w (f : fn) binding : bool =
  B.mem w.facts.top_level binding && ((not f.is_start) || Escapes.is_named_by_a_function w.escapes binding)

let function_name w binding =
  match B.find_opt w.facts.functions binding with Some (_, (f : Program_facts.top_function)) -> Some f.definition.name | None -> None

let drops w name = Option.value ~default:true (Hashtbl.find_opt w.t.drops name)

let is_held_root w receiver : bool = Owned_frees.is_held_place w.owned receiver

(* A slotted block site's kind: an object literal's from its place
   (Value_records), any other's its own. *)
let block_kind w (e : expression) =
  match e with Object_lit _ -> w.answers.record_kind e | _ -> kind w e

(* ---- Pass 1: drop points, calls, the values given to string locals. ---- *)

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
  | Assign { target; value; _ } -> (
      match target with
      | To_name _ -> [ value ]
      | To_member (r, _) -> [ r; value ]
      | To_index { receiver; key; _ } -> [ receiver; key; value ])
  | Update { target = To_member (r, _); _ } -> [ r ]
  | Update { target = To_index { receiver; key; _ }; _ } -> [ receiver; key ]
  | Update _ -> []
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | New (callee, arguments, _) -> callee :: elements arguments
  | Chain x -> [ x ]
  | Destructure (_, x, _) -> [ x ]
  | Instance (_, x) -> [ x ]
  | Instance_of (a, b, _, _) -> [ a; b ]
  | Function _ -> []

let dropping w (f : fn) = Hashtbl.replace w.dropping f.name ()

(* A new string a store takes at once (a field's or an item's value, a
   literal's part, a push's argument, `o.k += x` itself): its holder is the
   place, so its site keeps no slot (one holder, moved in), and an
   overwrite frees it. *)
let taken w (e : expression) =
  match Escapes.site_at w.escapes e, Escapes.site_index w.escapes e with
  | Some site, Some n when is_text_form site.form -> Hashtbl.replace w.t.taken n ()
  | _ -> ()

(* Whether [e], given to [binding], is its append: `s += x` or `s + x`. *)
let is_own_append binding (e : expression) : bool =
  match e with
  | Assign { target = To_name (_, Local { binding = b; _ }, _); operator = Combine Add; _ } -> Binding.compare b binding = 0
  | Binary { operator = Add; left = Name (_, Local { binding = b; _ }, _); _ } -> Binding.compare b binding = 0
  | _ -> false

let rec scanned w (f : fn) (e : expression) =
  (match e with
   | Assign { target = To_member _ | To_index _; operator = Set; value; _ } -> taken w value
   | Assign { target = To_member _; operator = Combine _; _ } -> taken w e
   | Array_lit (items, _) -> List.iter (function Single x -> taken w x | Spread _ -> ()) items
   | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> taken w value | Object_spread _ -> ()) parts
   | Call { callee = Member { key = "push" | "unshift"; _ }; arguments; _ } -> List.iter (function Single x -> taken w x | Spread _ -> ()) arguments
   | _ -> ());
  (match e with
   | Call { callee = Name (_, Local { binding; _ }, _); _ } -> (
       match function_name w binding with Some g -> Hashtbl.replace w.called f.name (g :: Option.value ~default:[] (Hashtbl.find_opt w.called f.name)) | None -> ())
   | Call { callee = Member { key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ } -> (
       match function_name w binding with Some g -> Hashtbl.replace w.called f.name (g :: Option.value ~default:[] (Hashtbl.find_opt w.called f.name)) | None -> ())
   | Assign { target = To_member (receiver, _) | To_index { receiver; _ }; _ } ->
       if is_text_store w e then dropping w f;
       if is_held_root w receiver && is_block_kind (stored_kind w e) then dropping w f
   | Assign { target = To_name (_, Local { binding; _ }, _); _ } when is_global w f binding && is_text_binding w binding -> dropping w f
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

let given w (f : fn) binding source =
  B.replace w.locals binding ();
  w.given := (binding, source, f.name) :: !(w.given)

(* A statement's parts, in the order it runs them: the ONE list every
   walk here takes (scanned_statement, risk_marked, placed_statement), so no
   walk can skip a part another sees (the third re-review: the risk walk
   left out a for's update). Each part's role says how its value is used:
   an expression statement's expression, a declarator, a test, a subject
   that outlives its statement (a for-of's iterable, a switch's
   discriminant), a returned value, and a statement inside (a for's init,
   its update as the expression statement Lower lowers it as, a body). *)
type part =
  | Effect of expression
  | Declared of declarator
  | Test of expression
  | Subject of expression
  | Returned of expression
  | Inner of statement

let parts (s : statement) : part list =
  match s with
  | Expression e -> [ Effect e ]
  | Declare (_, declarators) -> Long_lists.map (fun d -> Declared d) declarators
  | If (test, yes, no) -> [ Test test; Inner yes; Inner no ]
  | While { test; body; _ } -> [ Test test; Inner body ]
  | For { init; test; update; body; _ } ->
      Long_lists.append (Inner init :: Option.to_list (Option.map (fun t -> Test t) test))
        (Long_lists.append (Option.to_list (Option.map (fun u -> Inner (Expression u)) update)) [ Inner body ])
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
  (* A for-of's names, given each item. *)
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
      | Effect e ->
          (* A string name's append, kept for its plan (of_program). *)
          (match e with
           | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value; _ } when is_text_binding w binding ->
               w.appends := (f, e, binding, value) :: !(w.appends)
           | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = Binary { right; _ } as value; _ }
             when is_text_binding w binding && is_own_append binding value ->
               w.appends := (f, e, binding, right) :: !(w.appends)
           | _ -> ());
          (match e with
           | Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ } when is_text_binding w binding && not (is_global w f binding) ->
               given w f binding (Value (match operator with Set -> value | Combine _ | Logically _ -> e))
           | _ -> ());
          expr e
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

(* ---- The values. ---- *)

let fresh_site w e =
  match Escapes.site_at w.escapes e, Escapes.site_index w.escapes e with
  | Some site, Some n when is_text_form site.form -> Some n
  | _ -> None

let is_stable_site w n : bool = (w.slotted n && not (Hashtbl.mem w.t.taken n)) || w.in_reset_pass n

let rank = function Static -> 0 | Stable -> 1 | Local_held -> 2 | Heap_read -> 3 | Owned -> 4
let joined a b = if rank a >= rank b then a else b

let rec value_class w (f : fn) (e : expression) : value =
  match e with
  | _ when w.constant_text e -> Static
  | Conditional (_, a, b) -> joined (value_class w f a) (value_class w f b)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when B.mem w.facts.functions binding -> Owned
  | Name (_, Local { binding; _ }, _) ->
      if is_global w f binding then Heap_read else if B.mem w.t.holding binding then Local_held else Stable
  (* A store's value is its place's. *)
  | Assign { target = To_member _ | To_index _; _ } -> Heap_read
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

(* Whether [e] may drop a string while it runs: a call of a function that
   drops, or a drop point of its own (a string or a held block stored, a
   Map's set or delete that may drop, a global string given a new value).
   A heap read used in such an expression takes a unit for its statement
   (the use, then the drop, must not free it under the use).
   Its limit (the re-review's finding 4): a call is known only by a declared
   function's name, so a call through a function value (a closure) is never
   seen to drop, and a dropped string an array's pop, shift or splice hands
   back is no drop point here. The wasm lowering refuses both today
   (closures, and pop/shift/splice "not compiled yet"); whichever lands
   first must teach this check, and drops(f)'s scan, about itself. *)
let rec contains_drop w (f : fn) (e : expression) : bool =
  (match e with
   | Call { callee = Name (_, Local { binding; _ }, _); _ } -> (match function_name w binding with Some g -> drops w g | None -> false)
   | Assign { target = To_member (receiver, _) | To_index { receiver; _ }; _ } ->
       is_text_store w e || (is_held_root w receiver && is_block_kind (stored_kind w e))
   | Assign { target = To_name (_, Local { binding; _ }, _); _ } -> is_global w f binding && is_text_binding w binding
   | _ -> false)
  || (match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
      | Some (Method { operation = Put | Delete; collection; receiver; _ }) -> holds_texts collection || is_held_root w receiver
      | _ -> false)
  || List.exists (contains_drop w f) (children e)

(* ---- Pass 2: each string node's action. ---- *)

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
  (* A heap read given to a callee that may drop it, or in a statement that
     may drop it while it runs (a sibling argument's call): a unit for the
     statement. *)
  | Argument g, Heap_read when drops w g || risky -> Share_drop_after
  | Argument _, _ -> Nothing
  (* A string a for-of walks or a switch dispatches on outlives its
     statement: any but a constant or a new one takes a unit for the scope,
     so an append to its name inside the body (in place at count 0) or a
     drop can't touch the block under the walk. *)
  | Hold, Owned -> Held
  | Hold, Static -> Nothing
  | Hold, (Stable | Local_held | Heap_read) -> Share_held
  | Inert, _ -> Nothing

let rec placed w (f : fn) (place : place) (e : expression) =
  if is_text w e then begin
    let v = value_class w f e in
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
      | Assign { target = To_member (r, _); operator = Set; value; _ } -> use r; take value
      | Assign { target = To_index { receiver; key; _ }; operator = Set; value; _ } -> use receiver; use key; take value
      | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ } -> bound w f binding value
      | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts.functions binding ->
          let g = Option.get (function_name w binding) in
          List.iter (placed w f (Argument g)) (elements arguments)
      | Call { callee = Member { receiver; key = "push" | "unshift"; _ }; arguments; _ } ->
          use receiver;
          List.iter take (elements arguments)
      | Conditional (test, a, b) -> use test; use a; use b
      | _ -> List.iter use (children e))

(* A value given to [binding]: a Holding local or a global takes a unit; a
   Borrowed local's value is stable by its mode. *)
and bound w (f : fn) binding value =
  if is_global w f binding || B.mem w.t.holding binding then begin
    B.replace w.t.counted_names binding ();
    placed w f Take value
  end
  else placed w f Inert value

(* A compound assignment's read of its own target (`p += v`: p's old
   value read, then v run, then the joined value written) is a read the
   tree has no node for: Lower's combined makes it. Read in this walk as
   the read of p before v, under v's risk, it takes a unit while v runs
   when v may drop p's string (held_reads), whatever p's kind: a field, a
   global. A Holding local's needs none (nothing else can drop it). Lower
   asks is_target_read_held and carries it out. *)
let target_read_held w (f : fn) (e : expression) =
  match e with
  | Assign { target; operator = Combine _; value; _ } ->
      let counted_place =
        match target with
        | To_member _ -> is_text_store w e
        | To_name (_, Local { binding; _ }, _) -> is_global w f binding && is_text_binding w binding
        | To_name _ | To_index _ -> false
      in
      if counted_place && contains_drop w f value then Nodes.replace w.t.held_reads e ()
  | _ -> ()

(* Every node under a root that may drop, marked under risk: a root is an
   expression a statement runs itself (each part but a statement inside).
   A statement's own last write to a name is no drop under its reads: an
   assignment's root is its value. *)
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
      | Effect e ->
          target_read_held w f e;
          marked (match e with Assign { target = To_name _; value; _ } -> value | _ -> e)
      | Declared d -> Option.iter marked d.init
      | Test e | Subject e | Returned e -> marked e
      | Inner s -> risk_marked w f s)
    (parts s)

let rec placed_statement w (f : fn) ~result_text (s : statement) =
  let use = placed w f Use in
  List.iter
    (fun part ->
      match part with
      | Effect (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) -> bound w f binding value
      | Effect (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine _; value; _ }) when is_text_binding w binding -> use value
      | Effect e -> use e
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
      appends = Nodes.create 16; held_reads = Nodes.create 16; counted_names = B.create 16 }
  in
  let sites = Array.of_list (Escapes.sites escapes) in
  let slotted_all = Array.mapi (fun n site -> keeps_slots && is_slotted ~in_reset_pass ~scalar_replaced ~owned n site) sites in
  let slotted n = slotted_all.(n) in
  let w =
    { facts; escapes; answers; owned; in_reset_pass; constant_text = is_constant_text; sites; slotted; t; given = ref []; locals = B.create 16; called = Hashtbl.create 16; dropping = Hashtbl.create 16; appends = ref [] }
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
  (* drops(f): its own drop points, or any callee's, to a fixed point. *)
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
  (* The modes, to a fixed point: a local becomes Holding at an unstable
     value, which may make a value of it unstable for another. *)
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
  (* Each counted name's append (a Holding local's, a global's): its plan,
     the one decision of how it is written, and its site keeps no slot (the
     name holds the one unit). In place unless its right side is no string,
     or the name is a global whose right side may drop it (then the old
     string holds a unit while the right side runs). *)
  List.iter (fun (f : fn) -> List.iter (risk_marked w f) f.statements) all;
  List.iter
    (fun ((f : fn), (e : expression), binding, (right : expression)) ->
      if is_global w f binding || B.mem t.holding binding then begin
        let site = match e with Assign { operator = Set; value; _ } -> value | _ -> e in
        taken w site;
        (* `g = g + v`'s read of g is a node of its own (under v's risk);
           `g += v`'s is the target read (held_reads). *)
        let old_held = Nodes.mem t.held_reads e || (is_global w f binding && contains_drop w f right) in
        Nodes.replace t.appends e { in_place = is_text w right && not old_held; old_held }
      end)
    !(w.appends);
  (* The sites a Borrowed local may name (its value, an arm of it): their
     slots keep each value until a release (Escapes' frees). Every other
     slotted string site's slot drops its old value when it takes a new one
     (each other holder has a unit of its own). *)
  let rec borrowed_sites (e : expression) =
    match e with
    | Conditional (_, a, b) -> borrowed_sites a; borrowed_sites b
    | _ -> Option.iter (fun n -> Hashtbl.replace t.slot_borrowed n ()) (Escapes.site_index escapes e)
  in
  List.iter (fun (binding, source, _) -> match source with Value e when not (B.mem t.holding binding) -> borrowed_sites e | _ -> ()) !(w.given);
  List.iter (fun f -> List.iter (placed_statement w f ~result_text:false) f.statements) [ start ];
  List.iter
    (fun ((f : fn), (top : Program_facts.top_function)) ->
      let result_text = match top.signature with Some { result = Value shape; _ } -> Value_kind.of_shape shape = Some Value_kind.Text | _ -> false in
      List.iter (placed_statement w f ~result_text) f.statements)
    functions;
  t

(* Whether site [n] keeps a slot (is_slotted), counted strings considered:
   a site a store takes at once keeps none. Lower's slots ask this. *)
let is_slotted_site t ~in_reset_pass ~scalar_replaced ~owned n site : bool = is_slotted ~in_reset_pass ~scalar_replaced ~owned n site && not (Hashtbl.mem t.taken n)
let is_taken t n : bool = Hashtbl.mem t.taken n
(* The plan of a counted name's append, by its statement's expression; None
   for any other statement. *)
let append_plan t e = if t.counting then Nodes.find_opt t.appends e else None

(* Whether a compound assignment's read of its own target takes a unit
   while its right side runs (target_read_held). *)
let is_target_read_held t e : bool = t.counting && Nodes.mem t.held_reads e

(* Whether site [n]'s slot drops its old string when it takes a new one: a
   string site no Borrowed local may name. *)
let is_slot_dropping t n : bool = t.counting && not (Hashtbl.mem t.slot_borrowed n)

let counting t = t.counting
let action t e = if t.counting then Option.value ~default:Nothing (Nodes.find_opt t.actions e) else Nothing
let is_holding t binding : bool = t.counting && B.mem t.holding binding
(* Whether [binding]'s place counts its string, as its values were placed:
   a Holding local or a global (each value it is given takes a unit). *)
let is_counted_name t binding : bool = t.counting && B.mem t.counted_names binding
let is_owned_conditional t e : bool = t.counting && Nodes.mem t.owned_conditionals e
let site_kind t n = Hashtbl.find_opt t.site_kinds n
let needs_plans t = t.needs_plans
let drops t name = Option.value ~default:true (Hashtbl.find_opt t.drops name)

let action_text = function
  | Nothing -> "nothing" | Share -> "share" | Drop_after -> "drop after" | Share_drop_after -> "share, drop after"
  | Held -> "held" | Share_held -> "share, held"

(* The review aid, not held: each function's drops, each Holding local's
   declaring line and each action's count. *)
let dump (facts : Program_facts.t) t =
  let b = Buffer.create 256 in
  let names = List.sort compare (Hashtbl.fold (fun k _ acc -> k :: acc) t.drops []) in
  List.iter (fun n -> Buffer.add_string b (Printf.sprintf "drops %s %b\n" n (Hashtbl.find t.drops n))) names;
  let lines =
    List.sort compare
      (B.fold (fun binding () acc -> match B.find_opt facts.declarations binding with Some (p : Lexer.source_position) -> p.line :: acc | None -> acc) t.holding [])
  in
  Buffer.add_string b (Printf.sprintf "holding locals %d, declared at lines %s\n" (B.length t.holding) (String.concat " " (Long_lists.map string_of_int lines)));
  let counts = Hashtbl.create 8 in
  Nodes.iter (fun _ a -> Hashtbl.replace counts a (1 + Option.value ~default:0 (Hashtbl.find_opt counts a))) t.actions;
  List.iter
    (fun a -> Buffer.add_string b (Printf.sprintf "%s %d\n" (action_text a) (Option.value ~default:0 (Hashtbl.find_opt counts a))))
    [ Share; Drop_after; Share_drop_after; Held; Share_held ];
  Buffer.contents b
