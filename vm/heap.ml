(* Cut over from the transpiler's output for js/roc/Heap.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type cell_environment = 
(* port-suspect 2 anonymous-record-type: named for the record Cell's Environment holds (Roc line 167) *)
{ code : int; boxes : int Rlist.t }

type value = Number of float | Text of Text_value.t | Boolean of bool | Null | Undefined | Reference of int

type held_standing = 
(* port-suspect 2 anonymous-record-type: named for the record Held's Standing holds (Roc line 244) *)
{ key : value; value : value }

type property = { key : Rstr.t; value : value }

(* An object's own properties, in the order each key was first written
   (Inspect.properties_in_key_order puts the integer keys first at
   enumeration), with an index from key to slot once there are more than
   [scan_limit], so a read, a write or a key test is O(1) at any size.
   Mutable and owned by one cell: written in place, and never shared
   between cells, since every maker below builds a new one. *)
module Properties : sig
  type t
  val created : unit -> t
  val of_list : property Rlist.t -> t
  (* Each property written in order, so a later key's value wins and keeps
     the first one's place. *)
  val found : t -> Rstr.t -> value option
  val written : t -> Rstr.t -> value -> unit
  (* The key's value replaced in its place, or the key added last. *)
  val is_empty : t -> bool
  val listed : t -> property Rlist.t
  (* In the order the keys were first written: a copy, O(the count). *)
  val fold_values : t -> 'a -> ('a -> value -> 'a) -> 'a
end = struct
  module Slots = Hashtbl.Make (struct
    type t = string
    let equal = String.equal
    let hash = Hashtbl.hash
  end)

  type t = { mutable keys : string array; mutable values : value array; mutable count : int; mutable index : int Slots.t option }

  (* A scan of this many keys costs about what a hash costs, so a small
     object keeps no index. *)
  let scan_limit = 8

  let created () : t = { keys = [||]; values = [||]; count = 0; index = None }

  (* The key's slot in keys.(at .. count - 1), or -1: a function of its
     own, not a closure, so a scan allocates nothing. *)
  let rec scanned (keys : string array) (count : int) (key : string) (at : int) : int =
    if at = count then -1 else if String.equal keys.(at) key then at else scanned keys count key (at + 1)

  (* The key's slot, or -1. *)
  let slot_of (properties : t) (key : string) : int =
    match properties.index with
    | Some index -> (match Slots.find_opt index key with Some slot -> slot | None -> -1)
    | None -> scanned properties.keys properties.count key 0

  let found (properties : t) (key : string) : value option =
    let slot = slot_of properties key in
    if slot < 0 then None else Some properties.values.(slot)

  let grown (properties : t) : unit =
    let capacity = max 4 (2 * properties.count) in
    let keys = Array.make capacity "" in
    let values = Array.make capacity Undefined in
    Array.blit properties.keys 0 keys 0 properties.count;
    Array.blit properties.values 0 values 0 properties.count;
    properties.keys <- keys;
    properties.values <- values

  let indexed (properties : t) : unit =
    let index = Slots.create (2 * properties.count) in
    for at = 0 to properties.count - 1 do Slots.replace index properties.keys.(at) at done;
    properties.index <- Some index

  let written (properties : t) (key : string) (value : value) : unit =
    let slot = slot_of properties key in
    if slot >= 0 then properties.values.(slot) <- value
    else begin
      let at = properties.count in
      if at = Array.length properties.keys then grown properties;
      properties.keys.(at) <- key;
      properties.values.(at) <- value;
      properties.count <- at + 1;
      match properties.index with
      | Some index -> Slots.replace index key at
      | None -> if properties.count > scan_limit then indexed properties
    end

  let of_list (listed : property Rlist.t) : t =
    let properties = created () in
    Rlist.iter listed (fun (p : property) -> written properties p.key p.value);
    properties

  let is_empty (properties : t) : bool = properties.count = 0

  let listed (properties : t) : property Rlist.t =
    let rec from (at : int) (out : property Rlist.t) : property Rlist.t =
      if at = properties.count then out
      else from (at + 1) (Rlist.append out { key = properties.keys.(at); value = properties.values.(at) })
    in
    from 0 Rlist.empty

  let fold_values (properties : t) (init : 'a) (f : 'a -> value -> 'a) : 'a =
    let rec from (at : int) (acc : 'a) : 'a = if at = properties.count then acc else from (at + 1) (f acc properties.values.(at)) in
    from 0 init
end

(* An array's items: a growable array written in place, so a write, a
   push or a pop is O(1) amortized and a read allocates nothing. Owned by
   one cell and never shared between cells: every maker copies (of_list),
   and every reader that keeps items past a write or a callback takes a
   copy (listed), so no one sees another's later writes by accident. *)
module Items : sig
  type t
  val of_list : value Rlist.t -> t
  (* A copy of the list's values. *)
  val count : t -> int
  val value_at : t -> int -> value
  (* The item at a position, Undefined outside [0, count). *)
  val listed : t -> value Rlist.t
  (* A copy of every item, in order: O(the count). *)
  val listed_range : t -> start:int -> len:int -> value Rlist.t
  (* A copy of the items from start, at most len of them (Rlist.sublist's
     clipping): O(what it gives). *)
  val written : t -> int -> value -> unit
  (* The item at a position in [0, count] replaced, or appended at count;
     crashes past count. *)
  val pushed : t -> value Rlist.t -> unit
  val last_dropped : t -> unit
  (* The last item dropped; none on an empty array. *)
  val replaced : t -> value Rlist.t -> unit
  (* Every item replaced by the list's, in place. *)
  val iter : t -> (value -> unit) -> unit
end = struct
  type t = { mutable values : value array; mutable count : int }

  let of_list (listed : value Rlist.t) : t =
    let count = Rlist.len listed in
    let values = Array.make (max 4 count) Undefined in
    let at = ref 0 in
    Rlist.iter listed (fun value -> values.(!at) <- value; incr at);
    { values; count }

  let count (items : t) : int = items.count

  let value_at (items : t) (position : int) : value =
    if position < 0 || position >= items.count then Undefined else items.values.(position)

  let listed_range (items : t) ~(start : int) ~(len : int) : value Rlist.t =
    let start = max 0 start in
    let stop = if len <= 0 then start else min items.count (start + min len (items.count - start)) in
    let rec from (at : int) (out : value Rlist.t) : value Rlist.t =
      if at >= stop then out else from (at + 1) (Rlist.append out items.values.(at))
    in
    from start Rlist.empty

  let listed (items : t) : value Rlist.t = listed_range items ~start:0 ~len:items.count

  let room_for (items : t) (wanted : int) : unit =
    if wanted > Array.length items.values then begin
      let grown = Array.make (max wanted (2 * Array.length items.values)) Undefined in
      Array.blit items.values 0 grown 0 items.count;
      items.values <- grown
    end

  let written (items : t) (position : int) (value : value) : unit =
    if position < 0 || position > items.count then
      Crash.crash "Heap.Items.written: the interpreter writes inside an array or at its end"
    else begin
      if position = items.count then begin
        room_for items (position + 1);
        items.count <- position + 1
      end;
      items.values.(position) <- value
    end

  let pushed (items : t) (more : value Rlist.t) : unit =
    room_for items (items.count + Rlist.len more);
    Rlist.iter more (fun value -> items.values.(items.count) <- value; items.count <- items.count + 1)

  let last_dropped (items : t) : unit =
    if items.count > 0 then begin
      items.count <- items.count - 1;
      items.values.(items.count) <- Undefined
    end

  let replaced (items : t) (listed : value Rlist.t) : unit =
    let made = of_list listed in
    items.values <- made.values;
    items.count <- made.count

  let iter (items : t) (f : value -> unit) : unit =
    for at = 0 to items.count - 1 do f items.values.(at) done
end

type error_name = Plain_error | Type_error | Range_error | Reference_error | Syntax_error

type move = Forward | Back | Turn | Pen_up | Pen_down | Goto

type paint = Background | Fill | No_fill | Stroke | No_stroke | Line | Rect | Circle | Ellipse | Polygon | Words

type sense = Mouse_x | Mouse_y | Key_is_down

type timing = Set_timeout | Set_interval | Clear_timeout | Clear_interval

type native = Log | Floor | Ceil | Round | Trunc | Abs | Sign | Sqrt | Pow | Min | Max | Sin | Cos | Tan | Atan | Fround | Imul | Keys | Values | Entries | String_of | Number_of | From_char_code | Is_array | Array_from | Array_of | Is_integer | Paint of paint | Move of move | Sense of sense | Timing of timing | On_click | On_collect | Make_error of error_name | Make_map | Make_set

type closure = { fun_ : Ast.function_definition; scope : int }

type class_ = { names : Rstr.t Rlist.t; methods : int }

type view = Keys | Values | Entries

type iterator_place = { source : int; view : view; next : int }

type held = Standing of held_standing | Gone

type entry = { ordinal : int; held : held }

type table = { entries : entry Rlist.t; places : (Rstr.t, int) Rdict.t; size : int; next_ordinal : int }

type cell = Object of Properties.t | Instance of class_ * Properties.t | Array of Items.t | Fun of closure | Builtin of native * Properties.t | Namespace of Rstr.t * Properties.t | Timer_handle of int | Failure of error_name * Rstr.t | Map_of of table | Set_of of table | Iteration of iterator_place | Unready_variable | Variable of value | Environment of cell_environment

(* An array cell holding a copy of the values. *)
let array_of (values : value Rlist.t) : cell = Array (Items.of_list values)

type instance_read = { class_ : class_; properties : Properties.t; key : Rstr.t }

type entry_value_error = 
(* port-suspect 2 anonymous-union-type: named for the union entry_value takes as error (Roc line 288) *)
Missing

type entry_from_result = 
(* port-suspect 2 anonymous-union-type: named for the union entry_from takes as result (Roc line 383) *)
Met of entry | None_left

let error_name_text (name : error_name) : Rstr.t =
(match name with
| Plain_error -> ("Error")
| Type_error -> ("TypeError")
| Range_error -> ("RangeError")
| Reference_error -> ("ReferenceError")
| Syntax_error -> ("SyntaxError"))

let empty_table : table = ({ entries = Rlist.empty; places = (Rdict.empty); size = 0; next_ordinal = 0 } : table)

let identity_of (key : value) : Rstr.t =
(match key with
| Number (number) -> ((if (F64.is_nan (number)) then (begin
"nNaN"
end)
else ((if (F64.is_eq (number) (0.0)) then (begin
"n0"
end)
else (begin
("n" ^ ((Number_text.number_text (number))))
end)))))
(* A key's identity is a string the table compares and keeps, so a stored
   text is copied here: O(the key), the order of the key's own compare. *)
| Text (text) -> (("s" ^ (Text_value.to_string (text))))
| Boolean (truth) -> ((if truth then (begin
"t"
end)
else (begin
"f"
end)))
| Null -> ("l")
| Undefined -> ("u")
| Reference (id) -> (("r" ^ ((U64.to_str (id))))))

let table_of (cell : cell) : table =
(match cell with
| Map_of table | Set_of table -> table
| _ -> ((Crash.crash "Heap.table_of: the interpreter asks only a Map or a Set for its table")))

let entry_value (table : table) (key : value) : (value, entry_value_error) result =
(match (Rdict.get ((table).places) ((identity_of (key)))) with
| Ok (place) -> ((match (Rlist.get ((table).entries) (place)) with
| Ok (({ ordinal = _; held = Standing (entry); _ } : entry)) -> (Ok ((entry : held_standing).value))
| _ -> ((Crash.crash "Heap.entry_value: a place names a standing entry"))))
| Error (Key_not_found) -> (Error (Missing)))

let entry_with_value (({ ordinal = ordinal; held = held; _ } : entry) : entry) (value : value) : entry =
(match held with
| Standing { key = key; value = _; _ } -> (({ ordinal = ordinal; held = (Standing { key = key; value = value }) } : entry))
| Gone -> ((Crash.crash "Heap.entry_with_value: a place names a standing entry")))

let table_with (({ entries = entries; places = places; size = size; next_ordinal = next_ordinal; _ } : table) : table) (key : value) (value : value) : table =
begin
let identity = (identity_of (key)) in
(match (Rdict.get (places) (identity)) with
| Ok (place) -> (({ entries = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 306) *)
(match (Rlist.update (entries) (place) ((fun entry ->
(entry_with_value (entry) (value))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.table_with: a place names an entry")); places = places; size = size; next_ordinal = next_ordinal } : table))
| Error (Key_not_found) -> (begin
let kept = (match key with
| Number (number) when (F64.is_eq (number) (0.0)) -> (Number (0.0))
| _ -> (key)) in
(let evaluated_3 = (U64.plus (size) (1)) in
let evaluated_4 = (U64.plus (next_ordinal) (1)) in
({ entries = (Rlist.append (entries) (({ ordinal = next_ordinal; held = (Standing { key = kept; value = value }) } : entry))); places = (Rdict.insert (places) (identity) ((Rlist.len (entries)))); size = evaluated_3; next_ordinal = evaluated_4 } : table))
end))
end

let compacted ~entries:(entries) ~places:(places) ~size:(size) ~next_ordinal:(next_ordinal) : table =
begin
let kept = ref (Rlist.empty) in
let moved' = ref (Rlist.empty) in
Rlist.iter (entries) (fun entry ->
begin
moved' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 362) *)
(Rlist.append (!moved') ((Rlist.len (!kept))));
(match (entry).held with
| Standing (_) -> (begin
kept := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 365) *)
(Rlist.append (!kept) (entry));
()
end)
| Gone -> (()))
end);
let moved = !moved' in
({ entries = !kept; places = (Rdict.map (places) ((fun _ place ->

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 373) *)
(match (Rlist.get (moved) (place)) with Ok value -> value | Error _ -> (Crash.crash "Heap.compacted: a place names an entry"))))); size = size; next_ordinal = next_ordinal } : table)
end

let table_without (({ entries = entries; places = places; size = size; next_ordinal = next_ordinal; _ } : table) : table) (key : value) : table =
begin
let identity = (identity_of (key)) in
(match (Rdict.get (places) (identity)) with
| Ok (place) -> (begin
let marked = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 342) *)
(match (Rlist.update (entries) (place) ((fun ({ ordinal = ordinal; held = _; _ } : entry) ->
({ ordinal = ordinal; held = Gone } : entry)))) with Ok value -> value | Error _ -> (Crash.crash "Heap.table_without: a place names an entry")) in
let left = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 343) *)
(U64.minus (size) (1)) in
let remaining = (Rdict.remove (places) (identity)) in
(if (U64.is_gt (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 345) *)
(U64.minus ((Rlist.len (marked))) (left))) (left)) then (begin
(compacted ~entries:(marked) ~places:(remaining) ~size:(left) ~next_ordinal:(next_ordinal))
end)
else (begin
({ entries = marked; places = remaining; size = left; next_ordinal = next_ordinal } : table)
end))
end)
| Error (Key_not_found) -> (({ entries = entries; places = places; size = size; next_ordinal = next_ordinal } : table)))
end

let entry_from (table : table) (ordinal : int) : entry_from_result =
begin
let entries = (table).entries in
(match (Rlist.get (entries) (ordinal)) with
| Ok (entry) when (U64.is_eq ((entry).ordinal) (ordinal)) -> (Met (entry))
| _ -> (begin
let low = ref (0) in
let high = ref ((U64.min ((Rlist.len (entries))) ((U64.plus (ordinal) (1))))) in
while (U64.is_lt (!low) (!high)) do
begin
let middle = (U64.div_trunc_by ((U64.plus (!low) (!high))) (2)) in
let below = (match (Rlist.get (entries) (middle)) with
| Ok (entry) -> ((U64.is_lt ((entry).ordinal) (ordinal)))
| Error (Out_of_bounds) -> ((Crash.crash "Heap.entry_from: the search stays inside the entries"))) in
(if below then (begin
low := (U64.plus (middle) (1));
()
end)
else (begin
high := middle;
()
end))
end
done;
(match (Rlist.get (entries) (!low)) with
| Ok (entry) -> (Met (entry))
| Error (Out_of_bounds) -> (None_left))
end))
end

let cell_with_table (cell : cell) (write : (table -> table)) : cell =
(match cell with
| Map_of table -> Map_of (write table)
| Set_of table -> Set_of (write table)
| _ -> ((Crash.crash "Heap.cell_with_table: the interpreter writes entries only to a Map or a Set")))

(* port-suspect 4 long-function: 64 lines (Roc line 458) *)
let native_name (native : native) : Rstr.t =
(match native with
| Log -> ("log")
| Floor -> ("floor")
| Ceil -> ("ceil")
| Round -> ("round")
| Trunc -> ("trunc")
| Abs -> ("abs")
| Sign -> ("sign")
| Sqrt -> ("sqrt")
| Pow -> ("pow")
| Min -> ("min")
| Max -> ("max")
| Sin -> ("sin")
| Cos -> ("cos")
| Tan -> ("tan")
| Atan -> ("atan")
| Fround -> ("fround")
| Imul -> ("imul")
| Keys -> ("keys")
| Values -> ("values")
| Entries -> ("entries")
| String_of -> ("String")
| Number_of -> ("Number")
| From_char_code -> ("fromCharCode")
| Is_array -> ("isArray")
| Array_from -> ("from")
| Array_of -> ("of")
| Is_integer -> ("isInteger")
| Paint (paint) -> ((match paint with
| Background -> ("background")
| Fill -> ("fill")
| No_fill -> ("noFill")
| Stroke -> ("stroke")
| No_stroke -> ("noStroke")
| Line -> ("line")
| Rect -> ("rect")
| Circle -> ("circle")
| Ellipse -> ("ellipse")
| Polygon -> ("polygon")
| Words -> ("text")))
| Move (move) -> ((match move with
| Forward -> ("forward")
| Back -> ("back")
| Turn -> ("turn")
| Pen_up -> ("penUp")
| Pen_down -> ("penDown")
| Goto -> ("goto")))
| Sense (sense) -> ((match sense with
| Mouse_x -> ("mouseX")
| Mouse_y -> ("mouseY")
| Key_is_down -> ("keyIsDown")))
| Timing (timing) -> ((match timing with
| Set_timeout -> ("setTimeout")
| Set_interval -> ("setInterval")
| Clear_timeout -> ("clearTimeout")
| Clear_interval -> ("clearInterval")))
| On_click -> ("onClick")
| On_collect -> ("onCollect")
| Make_error (name) -> ((error_name_text (name)))
| Make_map -> ("Map")
| Make_set -> ("Set"))

(* The value under [key], or None when no property has it: one lookup in
   the properties' index (Properties.found). *)
let found_property (properties : Properties.t) (key : Rstr.t) : value option = Properties.found properties key

let property_value (properties : Properties.t) (key : Rstr.t) : value =
(match (found_property (properties) (key)) with Some value -> value | None -> Undefined)


