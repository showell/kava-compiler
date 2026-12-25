open Roc

type cell_environment = 
{ code : int; boxes : int Rlist.t }

type value = Number of float | Text of Text_value.t | Boolean of bool | Null | Undefined | Reference of int

type property = { key : Rstr.t; value : value }

module Properties : sig
  type t
  val created : unit -> t
  val of_list : property Rlist.t -> t
  val found : t -> Rstr.t -> value option
  val written : t -> Rstr.t -> value -> unit
  val is_empty : t -> bool
  val listed : t -> property Rlist.t
  val fold_values : t -> 'a -> ('a -> value -> 'a) -> 'a
end = struct
  module Slots = Hashtbl.Make (struct
    type t = string
    let equal = String.equal
    let hash = Hashtbl.hash
  end)

  type t = { mutable keys : string array; mutable values : value array; mutable count : int; mutable index : int Slots.t option }

  let scan_limit = 8

  let created () : t = { keys = [||]; values = [||]; count = 0; index = None }

  let rec scanned (keys : string array) (count : int) (key : string) (at : int) : int =
    if at = count then -1 else if String.equal keys.(at) key then at else scanned keys count key (at + 1)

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

module Items : sig
  type t
  val of_list : value Rlist.t -> t
  val count : t -> int
  val value_at : t -> int -> value
  val listed : t -> value Rlist.t
  val listed_range : t -> start:int -> len:int -> value Rlist.t
  val written : t -> int -> value -> unit
  val pushed : t -> value Rlist.t -> unit
  val last_dropped : t -> unit
  val replaced : t -> value Rlist.t -> unit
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

type native = Log | Floor | Ceil | Round | Trunc | Abs | Sign | Sqrt | Pow | Min | Max | Sin | Cos | Tan | Atan | Fround | Imul | Keys | Values | Entries | String_of | Number_of | From_char_code | Is_array | Array_from | Array_of | Range | Is_integer | Paint of paint | Move of move | Sense of sense | Timing of timing | On_click | On_collect

type closure = { fun_ : Ast.js_function_definition; scope : int }


type view = Keys | Values | Entries

type iterator_place = { source : int; view : view; next : int }

type cell = Object of Properties.t | Array of Items.t | Fun of closure | Builtin of native * Properties.t | Namespace of Rstr.t * Properties.t | Timer_handle of int | Failure of error_name * Rstr.t | Iteration of iterator_place | Unready_variable | Variable of value | Environment of cell_environment

let array_of (values : value Rlist.t) : cell = Array (Items.of_list values)

let error_name_text (name : error_name) : Rstr.t =
(match name with
| Plain_error -> ("Error")
| Type_error -> ("TypeError")
| Range_error -> ("RangeError")
| Reference_error -> ("ReferenceError")
| Syntax_error -> ("SyntaxError"))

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
| Range -> ("range")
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
| On_collect -> ("onCollect"))

let found_property (properties : Properties.t) (key : Rstr.t) : value option = Properties.found properties key

let property_value (properties : Properties.t) (key : Rstr.t) : value =
(match (found_property (properties) (key)) with Some value -> value | None -> Undefined)
