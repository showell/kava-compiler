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
  collection : Value_kind.t;  (* the receiver's kind, a Map_boxed or a Set_boxed *)
  operation : operation;
  key : expression;  (* the key, or a Set's item *)
  value : expression option;  (* set's value *)
  position : Lexer.source_position;  (* the call's, where kava proved get's trap *)
}

let is_collection (kind : Value_kind.t option) : bool =
  match kind with
  | Some (Map_boxed _ | Set_boxed _) -> true
  | Some (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _) | None -> false

(* `m.keys()`, `m.values()` or `m.entries()` of a typed Map: the walk and
   the Map. Typing keeps no shape at such a call (it is walked in place,
   never a value: LANGUAGE.md 2.14), so its kind is never asked. *)
let map_iterator ~kind_of (e : expression) : (walk * expression) option =
  match e with
  | Call { callee = Member { receiver; key = ("keys" | "values" | "entries") as part; _ }; arguments = []; _ } -> (
      match (kind_of receiver : Value_kind.t option) with
      | Some (Map_boxed _) -> Some ((match part with "keys" -> Keys | "values" -> Values | _ -> Entries), receiver)
      | Some (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _ | Set_boxed _) | None -> None)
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
          | Some (Map_boxed _) -> Some (Entries, iterable)
          | Some (Set_boxed _) -> Some (Items, iterable)
          | Some (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _) | None -> None))

(* A method call on a Map or a Set the lowering writes; None for any other
   call, a collection's other methods among them (Lower_refusals names
   them by collection_method). *)
let method_call ~kind_of (e : expression) : call option =
  match e with
  | Call { callee = Member { receiver; key = name; _ }; arguments; position; _ } -> (
      match (kind_of receiver : Value_kind.t option) with
      | Some ((Map_boxed _ | Set_boxed _) as collection) -> (
          let is_map : bool = match collection with Map_boxed _ -> true | _ -> false in
          let made operation key value = Some { receiver; collection; operation; key; value; position } in
          match name, arguments with
          | "get", [ Single key ] when is_map -> made Get key None
          | "set", [ Single key; Single value ] when is_map -> made Put key (Some value)
          | "add", [ Single key ] when not is_map -> made Add key None
          | "has", [ Single key ] -> made Has key None
          | "delete", [ Single key ] -> made Delete key None
          | _ -> None)
      | Some (F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _) | None -> None)
  | _ -> None

(* The method's name of a call whose receiver is a Map or a Set, whatever
   the method: for Lower_refusals' text of one method_call doesn't take. *)
let collection_method ~kind_of (e : expression) : string option =
  match e with
  | Call { callee = Member { receiver; key; _ }; _ } when is_collection (kind_of receiver) -> Some key
  | _ -> None

(* `new Map()` or `new Set()`, with no source: the kind its typed place
   gives it (typing keeps none at a `new`, so the lowering's hint). *)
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

(* `m.size` or `s.size`. *)
let size_receiver ~kind_of (e : expression) : expression option =
  match e with
  | Member { receiver; key = "size"; _ } when is_collection (kind_of receiver) -> Some receiver
  | _ -> None
