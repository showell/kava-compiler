(* The one recogniser of the Map and Set forms the lowering meets (the
   city-maps design's section 3): which calls are a Map's or a Set's
   methods, which for-of heads walk one, and which `new` makes one. Every
   reader (Node_kinds, Lower_refusals, Escapes, Liveness, Pass_reset, Lower)
   asks here, so a form is recognised in one place. A node's kind is asked
   through [kind_of] (Node_kinds.natural), which Node_kinds itself passes,
   so this module sits below it. *)

open Ast

(* What a for-of over a Map or a Set binds: a Map's keys, its values, its
   entries (`[k, v]`, also a bare Map), or a Set's items. *)
type walk = Keys | Values | Entries | Items

(* A Map's or a Set's method, as the lowering writes it: get, set and its
   key's and value's places, has, delete, a Set's add. *)
type operation = Get | Put | Has | Delete | Add

type call = {
  receiver : expression;
  collection : Value_kind.t;  (* the receiver's kind, a Map or a Set *)
  operation : operation;
  key : expression;  (* the key, or a Set's item *)
  value : expression option;  (* set's value *)
  position : Lexer.source_position;  (* the call's, where kava proved get's trap *)
}

(* Each operation's method name, as method_call reads it. *)
let operation_name = function Get -> "get" | Put -> "set" | Has -> "has" | Delete -> "delete" | Add -> "add"

(* Every method name method_call writes, the one list of them. *)
let method_names = [ operation_name Get; operation_name Put; operation_name Has; operation_name Delete; operation_name Add ]

let is_collection (kind : Value_kind.t option) : bool =
  match kind with
  | Some (Map _ | Set _) -> true
  | Some (Number | Integer | Boolean | Text | Array _ | Object _) | None -> false

(* A Map's or a Set's key kind (a string's or an integer's), and a Map's
   values' kind. *)
let kinds (collection : Value_kind.t) : Value_kind.t * Value_kind.t option =
  let kind shape = match Value_kind.of_shape shape with Some k -> k | None -> invalid_arg "Map_forms: a key or a value of no kind" in
  match collection with
  | Map (key, value) -> (kind key, Some (kind value))
  | Set item -> (kind item, None)
  | Number | Integer | Boolean | Text | Array _ | Object _ -> invalid_arg "Map_forms: the kinds of no Map or Set"

(* `m.keys()`, `m.values()` or `m.entries()` of a typed Map: the walk and
   the Map. Typing keeps no shape at such a call (it is walked in place,
   never a value: LANGUAGE.md 2.14), so its kind is never asked. *)
let map_iterator ~kind_of (e : expression) : (walk * expression) option =
  match e with
  | Call { callee = Member { receiver; key = ("keys" | "values" | "entries") as part; _ }; arguments = []; _ } -> (
      match (kind_of receiver : Value_kind.t option) with
      | Some (Map _) -> Some ((match part with "keys" -> Keys | "values" -> Values | _ -> Entries), receiver)
      | Some (Number | Integer | Boolean | Text | Array _ | Object _ | Set _) | None -> None)
  | _ -> None

(* A for-of's iterable that walks a Map or a Set: its walk and the
   collection. *)
let walked ~kind_of (iterable : expression) : (walk * expression) option =
  match map_iterator ~kind_of iterable with
  | Some _ as walk -> walk
  | None -> (
      match iterable with
      | Call { callee = Member { key = "keys" | "values" | "entries"; _ }; arguments = []; _ } -> None
      | _ -> (
          match (kind_of iterable : Value_kind.t option) with
          | Some (Map _) -> Some (Entries, iterable)
          | Some (Set _) -> Some (Items, iterable)
          | Some (Number | Integer | Boolean | Text | Array _ | Object _) | None -> None))

(* A method call on a Map or a Set the lowering writes; None for any other
   call, a collection's other methods among them (Lower_refusals names
   them by collection_method). *)
let method_call ~kind_of (e : expression) : call option =
  match e with
  | Call { callee = Member { receiver; key = name; _ }; arguments; position; _ } -> (
      match (kind_of receiver : Value_kind.t option) with
      | Some ((Map _ | Set _) as collection) -> (
          let is_map : bool =
            match collection with
            | Map _ -> true
            | Set _ | Number | Integer | Boolean | Text | Array _ | Object _ -> false
          in
          let made operation key value = Some { receiver; collection; operation; key; value; position } in
          match name, arguments with
          | "get", [ Single key ] when is_map -> made Get key None
          | "set", [ Single key; Single value ] when is_map -> made Put key (Some value)
          | "add", [ Single key ] when not is_map -> made Add key None
          | "has", [ Single key ] -> made Has key None
          | "delete", [ Single key ] -> made Delete key None
          | _ -> None)
      | Some (Number | Integer | Boolean | Text | Array _ | Object _) | None -> None)
  | _ -> None

(* The method's name of a call whose receiver is a Map or a Set, whatever
   the method: for Lower_refusals' text of one method_call doesn't take. *)
let collection_method ~kind_of (e : expression) : string option =
  match e with
  | Call { callee = Member { receiver; key; _ }; _ } when is_collection (kind_of receiver) -> Some key
  | _ -> None

(* `new Map()` or `new Set()`, with no source: the kind its typed place
   gives it (typing keeps none at a `new`, so the place's kind: wasm's
   Lower.known makes it there). *)
let is_made (e : expression) : bool =
  match e with
  | New (Name (("Map" | "Set"), Global _, _), [], _) -> true
  | _ -> false

(* `new Map(source)` or `new Set(source)`: a collection made from items,
   which no corpus program's wasm needs yet (Lower_refusals names it). *)
let is_made_with_source (e : expression) : bool =
  match e with
  | New (Name (("Map" | "Set"), Global _, _), _ :: _, _) -> true
  | _ -> false

(* A name a walk binds: its text, its slot and its place. *)
type target = { name : string; slot : slot; at : Lexer.source_position }

let named (pattern : pattern) : target option =
  match pattern with
  | Leaf (To_name (name, slot, at)) -> Some { name; slot; at }
  | Leaf (To_member _ | To_index _) | Array_pattern _ | Object_pattern _ -> None

(* An entries walk's `[key, value]`: two plain names, no default, no
   rest (typing's own rule for a Map's entry, Typing_walk's For_of). *)
let entry_targets (pattern : pattern) : (target * target) option =
  match pattern with
  | Array_pattern ([ Item { pattern = key; default = None }; Item { pattern = value; default = None } ], None) -> (
      match named key, named value with
      | Some k, Some v -> Some (k, v)
      | _ -> None)
  | _ -> None

(* Each binding a for-of's pattern names when it is a plain name or a
   Map's `[key, value]`: the declarations' one rule for both
   (Program_facts, Liveness). *)
let pattern_bindings (pattern : pattern) : (Binding.t * string * Lexer.source_position) list =
  let bound (t : target) = match t.slot with Local { binding; _ } -> [ (binding, t.name, t.at) ] | _ -> [] in
  match named pattern, entry_targets pattern with
  | Some t, _ -> bound t
  | None, Some (k, v) -> Long_lists.append (bound k) (bound v)
  | None, None -> []

(* `m.size` or `s.size`. *)
let size_receiver ~kind_of (e : expression) : expression option =
  match e with
  | Member { receiver; key = "size"; _ } when is_collection (kind_of receiver) -> Some receiver
  | _ -> None

(* A call or a read on a Map or a Set, classified once: a Map's walk
   written in place (keys(), values(), entries()), a method the lowering
   writes, the size, or another method by its name. *)
type form = Iterator of walk * expression | Method of call | Size of expression | Unwritten_method of string

let form ~kind_of (e : expression) : form option =
  match map_iterator ~kind_of e with
  | Some (walk, receiver) -> Some (Iterator (walk, receiver))
  | None -> (
      match method_call ~kind_of e with
      | Some c -> Some (Method c)
      | None -> (
          match size_receiver ~kind_of e with
          | Some receiver -> Some (Size receiver)
          | None -> Option.map (fun name -> Unwritten_method name) (collection_method ~kind_of e)))
