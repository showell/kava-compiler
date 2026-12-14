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

type error_name = Plain_error | Type_error | Range_error | Reference_error | Syntax_error

type move = Forward | Back | Turn | Pen_up | Pen_down | Goto

type paint = Background | Fill | No_fill | Stroke | No_stroke | Line | Rect | Circle | Ellipse | Polygon | Words

type sense = Mouse_x | Mouse_y | Key_is_down

type timing = Set_timeout | Set_interval | Clear_timeout | Clear_interval

type native = Log | Floor | Ceil | Round | Trunc | Abs | Sign | Sqrt | Pow | Min | Max | Sin | Cos | Tan | Atan | Fround | Keys | Values | Entries | String_of | From_char_code | Is_array | Array_from | Array_of | Is_integer | Paint of paint | Move of move | Sense of sense | Timing of timing | On_click | On_collect | Make_error of error_name | Make_map | Make_set

type closure = { fun_ : Ast.function_definition; scope : int }

type class_ = { names : Rstr.t Rlist.t; methods : int }

type free = Free_at of int | None_free

type view = Keys | Values | Entries

type iterator_place = { source : int; view : view; next : int }

type held = Standing of held_standing | Gone

type entry = { ordinal : int; held : held }

type table = { entries : entry Rlist.t; places : (Rstr.t, int) Rdict.t; size : int; next_ordinal : int }

type cell = Object of property Rlist.t | Instance of class_ * property Rlist.t | Array of value Rlist.t | Fun of closure | Builtin of native * property Rlist.t | Namespace of Rstr.t * property Rlist.t | Timer_handle of int | Failure of error_name * Rstr.t | Map_of of table Rlist.t | Set_of of table Rlist.t | Iteration of iterator_place | Unready_variable | Variable of value | Environment of cell_environment | Freed of free

type allocated = { cells : cell Rlist.t; free : free; id : int }

type instance_read = { class_ : class_; properties : property Rlist.t; key : Rstr.t }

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

let cell_at (cells : cell Rlist.t) (id : int) : cell =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 524) *)
(match (Rlist.get (cells) (id)) with Ok value -> value | Error _ -> (Crash.crash "Heap.cell_at: a Ref names a cell the heap has"))

let allocated (cells : cell Rlist.t) (free : free) (cell : cell) : allocated =
(match free with
| None_free -> (begin
let id = (Rlist.len (cells)) in
({ cells = (Rlist.append (cells) (cell)); free = None_free; id = id } : allocated)
end)
| Free_at (id) -> (begin
let next = (match (cell_at (cells) (id)) with
| Freed (
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 192) *)
after) -> (after)
| _ -> ((Crash.crash "Heap.allocated: the free list names only freed cells"))) in
({ cells = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 195) *)
(match (Rlist.set (cells) (id) (cell)) with Ok value -> value | Error _ -> (Crash.crash "Heap.allocated: a free cell the heap has")); free = next; id = id } : allocated)
end))

let in_use_count (cells : cell Rlist.t) (free : free) : int =
begin
let free_cells = (0) in
let at = (free) in
let rec loop_1 at free_cells =
(if ((at) <> (None_free)) then (begin
let at = (match at with
| Free_at (id) -> ((match (cell_at (cells) (id)) with
| Freed (
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 210) *)
after) -> (after)
| _ -> ((Crash.crash "Heap.in_use_count: the free list names only freed cells"))))
| None_free -> (None_free)) in
let free_cells = ((free_cells) + (1)) in
(loop_1 (at) (free_cells))
end)
else (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 217) *)
(U64.minus ((Rlist.len (cells))) (free_cells))))
in
loop_1 at free_cells
end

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
| Map_of (tables) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 282) *)
(match (Rlist.first (tables)) with Ok value -> value | Error _ -> (Crash.crash "Heap.table_of: a Map holds its table")))
| Set_of (tables) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 283) *)
(match (Rlist.first (tables)) with Ok value -> value | Error _ -> (Crash.crash "Heap.table_of: a Set holds its table")))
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

let tables_with (tables : table Rlist.t) (write : (table -> table)) : table Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 444) *)
(match (Rlist.update (tables) (0) (write)) with Ok value -> value | Error _ -> (Crash.crash "Heap.tables_with: a Map or a Set holds its table"))

let cell_with_table (cell : cell) (write : (table -> table)) : cell =
(match cell with
| Map_of (tables) -> (Map_of ((tables_with (tables) (write))))
| Set_of (tables) -> (Set_of ((tables_with (tables) (write))))
| _ -> ((Crash.crash "Heap.cell_with_table: the interpreter writes entries only to a Map or a Set")))

let with_entry (cells : cell Rlist.t) (id : int) (key : value) (value : value) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 415) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(cell_with_table (cell) ((fun table ->
(table_with (table) (key) (value)))))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_entry: a Ref names a cell the heap has"))

let without_entry (cells : cell Rlist.t) (id : int) (key : value) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 422) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(cell_with_table (cell) ((fun table ->
(table_without (table) (key)))))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.without_entry: a Ref names a cell the heap has"))

let cleared (cells : cell Rlist.t) (id : int) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 429) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(cell_with_table (cell) ((fun table ->
({ (empty_table) with next_ordinal = (table).next_ordinal } : table))))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.cleared: a Ref names a cell the heap has"))

let with_iterator_at (cells : cell Rlist.t) (id : int) (next : int) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 449) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(match cell with
| Iteration (walk) -> ((Iteration { walk with next = next }))
| _ -> ((Crash.crash "Heap.with_iterator_at: the interpreter moves only an iterator on")))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_iterator_at: a Ref names a cell the heap has"))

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
| Keys -> ("keys")
| Values -> ("values")
| Entries -> ("entries")
| String_of -> ("String")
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

(* The value under [key], or None when no property has it: the one scan
   every property read makes, so a read scans the properties once, whether
   it finds the key or not. *)
let found_property (properties : property Rlist.t) (key : Rstr.t) : value option =
(match (Rlist.find_first (properties) ((fun found ->
(Rstr.is_eq ((found : property).key) (key))))) with
| Ok (found) -> (Some ((found : property).value))
| Error (No_match) -> None)

let property_value (properties : property Rlist.t) (key : Rstr.t) : value =
(match (found_property (properties) (key)) with Some value -> value | None -> Undefined)

(* port-suspect 2 record-as-named-arguments: 3 callers, not all literals; reads every field; suggested: instance_property cells ~class ~properties ~key (Roc line 543) *)
let instance_property (cells : cell Rlist.t) (({ class_ = 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 543) *)
class_; properties = properties; key = key; _ } : instance_read) : instance_read) : (value, entry_value_error) result =
(match (found_property (properties) (key)) with
| Some (found) -> (Ok (found))
| None -> ((match (cell_at (cells) ((class_).methods)) with
| Object (methods) -> ((match (found_property (methods) (key)) with
| Some (found) -> (Ok (found))
| None -> (Error (Missing))))
| _ -> ((Crash.crash "Heap.instance_property: a class's table is an object")))))

let properties_with (properties : property Rlist.t) (key : Rstr.t) (value : value) : property Rlist.t =
(match (Rlist.find_first_index (properties) ((fun found ->
(Rstr.is_eq ((found : property).key) (key))))) with
| Ok (position) -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 559) *)
(match (Rlist.set (properties) (position) (({ key = key; value = value } : property))) with Ok value -> value | Error _ -> (Crash.crash "Heap.properties_with: the index was just found")))
| Error (No_match) -> ((Rlist.append (properties) (({ key = key; value = value } : property)))))

let with_property (cells : cell Rlist.t) (id : int) (key : Rstr.t) (value : value) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 568) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(match cell with
| Object (properties) -> (Object ((properties_with (properties) (key) (value))))
| Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 572) *)
class_, properties) -> (begin
let written = (properties_with (properties) (key) (value)) in
Instance (class_, written)
end)
| _ -> ((Crash.crash "Heap.with_property: the interpreter writes properties only to objects")))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_property: a Ref names a cell the heap has"))

let items_with (items : value Rlist.t) (position : int) (value : value) : value Rlist.t =
(if (U64.is_eq (position) ((Rlist.len (items)))) then (begin
(Rlist.append (items) (value))
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 599) *)
(match (Rlist.set (items) (position) (value)) with Ok value -> value | Error _ -> (Crash.crash "Heap.items_with: the interpreter writes inside an array or at its end"))
end))

let with_item (cells : cell Rlist.t) (id : int) (position : int) (value : value) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 583) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(match cell with
| Array (items) -> (Array ((items_with (items) (position) (value))))
| _ -> ((Crash.crash "Heap.with_item: the interpreter writes items only to arrays")))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_item: a Ref names a cell the heap has"))

let with_items_pushed (cells : cell Rlist.t) (id : int) (values : value Rlist.t) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 607) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(match cell with
| Array (items) -> (Array ((Rlist.concat (items) (values))))
| _ -> ((Crash.crash "Heap.with_items_pushed: the interpreter pushes only onto arrays")))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_items_pushed: a Ref names a cell the heap has"))

let with_last_dropped (cells : cell Rlist.t) (id : int) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 617) *)
(match (Rlist.update (cells) (id) ((fun cell ->
(match cell with
| Array (items) -> (Array ((Rlist.drop_last (items) (1))))
| _ -> ((Crash.crash "Heap.with_last_dropped: the interpreter pops only arrays")))))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_last_dropped: a Ref names a cell the heap has"))

let with_items (cells : cell Rlist.t) (id : int) (values : value Rlist.t) : cell Rlist.t =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 628) *)
(match (Rlist.set (cells) (id) (Array (values))) with Ok value -> value | Error _ -> (Crash.crash "Heap.with_items: a Ref names a cell the heap has"))
