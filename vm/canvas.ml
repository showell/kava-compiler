(* Cut over from the transpiler's output for js/roc/Canvas.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type effect_ = Log of Rstr.t | Background of Rstr.t | Fill of Rstr.t | No_fill | Stroke of { color : Rstr.t; width : float } | No_stroke | Line of { x1 : float; y1 : float; x2 : float; y2 : float } | Rect of { x : float; y : float; w : float; h : float } | Circle of { x : float; y : float; r : float } | Ellipse of { x : float; y : float; rx : float; ry : float } | Polygon of float Rlist.t | Words of { text : Rstr.t; x : float; y : float; size : float }

type axis = X | Y

type key_state = Down | Up

type sweep = { cells : int; 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 75) *)
before : int; live : int }

type host = { emit : (effect_ -> unit); pointer : (axis -> float); key : (Rstr.t -> key_state); collected : (sweep -> unit) }

type turtle = { x : float; y : float; heading : float; pen : key_state }

type given = { arguments : Builtin_arguments.t; store : Heap_store.t }

type moved_drawn = 
(* port-suspect 2 anonymous-union-type: named for the union in Moved's field drawn (Roc line 337) *)
effect_ option

type moved = { turtle : turtle; drawn : moved_drawn }

type run_limits_argument = 
(* port-suspect 2 anonymous-record-type: named for the record run_limits takes as argument (Roc line 103) *)
{ steps : int; effects : int }

type numbers_given_argument = 
(* port-suspect 2 anonymous-record-type: named for the record numbers_given takes as argument (Roc line 228) *)
{ count : int; call : Rstr.t }

type optional_number_argument = 
(* port-suspect 2 anonymous-record-type: named for the record optional_number takes as argument (Roc line 260) *)
{ position : int; default : float; name : Rstr.t }

type color_at_argument = 
(* port-suspect 2 anonymous-record-type: named for the record color_at takes as argument (Roc line 276) *)
{ position : int; name : Rstr.t }

type moved_argument = 
(* port-suspect 2 anonymous-record-type: named for the record moved takes as argument (Roc line 340) *)
{ move : Heap.move; arguments : Builtin_arguments.t }

type went_argument = 
(* port-suspect 2 anonymous-record-type: named for the record went takes as argument (Roc line 373) *)
{ x : float; y : float }

type direction_result = 
(* port-suspect 2 anonymous-record-type: named for the record direction takes as result (Roc line 395) *)
{ sin : float; cos : float }

let run_limits : run_limits_argument = ({ steps = 3000000; effects = 20000 } : run_limits_argument)

let frame_limits : run_limits_argument = ({ steps = 300000; effects = 20000 } : run_limits_argument)

let frames_per_second : int = 30

let turtle_start : turtle = ({ x = 200.0; y = 200.0; heading = 0.0; pen = Down } : turtle)

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 255) *)
let at (given : float Rlist.t) (position : int) : float =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 255) *)
(match (Rlist.get (given) (position)) with Ok value -> value | Error _ -> (Crash.crash "Canvas.at: Canvas.numbers_given answers as many as it is asked for"))

let is_color_byte (byte : int) : bool =
(((((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (122 (* 'z' *)))))) || ((((((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (90 (* 'Z' *)))))) || ((((((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))) || ((((U8.is_eq (byte) (35 (* '#' *)))) || ((((U8.is_eq (byte) (40 (* '(' *)))) || ((((U8.is_eq (byte) (41 (* ')' *)))) || ((((U8.is_eq (byte) (44 (* ',' *)))) || ((((U8.is_eq (byte) (46 (* '.' *)))) || ((((U8.is_eq (byte) (37 (* '%' *)))) || ((U8.is_eq (byte) (32 (* ' ' *)))))))))))))))))))))

(* A color's text: 1 to 64 bytes, each a color byte, read in place. *)
let is_color_text (color : Rstr.t) : bool =
  let length = String.length color in
  length > 0 && length <= 64 && String.for_all (fun byte -> is_color_byte (Char.code byte)) color

let color_at (arguments : Builtin_arguments.t) ~position:(position) ~name:(name) : Rstr.t =
(match (Builtin_arguments.at arguments position) with
| Heap.Text (color) when (is_color_text ((Text_value.to_string (color)))) -> ((Text_value.to_string (color)))
| _ -> ((raise (Run_status.Refused (Run_status.Unsupported (("unsupported: " ^ (name) ^ " of anything but a CSS color string")))))))

let corners (store : Heap_store.t) (arguments : Builtin_arguments.t) : float Rlist.t =
begin
let refused = Run_status.Unsupported ("unsupported: polygon(points) of anything but an array of three or more [x, y] arrays") in
let points = (match (Builtin_arguments.at arguments 0) with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> (Heap.Items.listed items)
| _ -> (((raise (Run_status.Refused (refused)))))))
| _ -> (((raise (Run_status.Refused (refused)))))) in
(if (U64.is_lt ((Rlist.len (points))) (3)) then (begin
(raise (Run_status.Refused (refused)))
end)
else (let coordinates = ref (Rlist.empty) in
Rlist.iter (points) (fun point ->
begin
(match point with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> ((match (Rlist.first_items (Heap.Items.listed_range items ~start:0 ~len:3) 3) with
| [Heap.Number (x); Heap.Number (y)] -> (begin
coordinates := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 322) *)
(Rlist.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 322) *)
(Rlist.append (!coordinates) (x))) (y));
()
end)
| _ -> (((raise (Run_status.Refused (refused)))))))
| _ -> (((raise (Run_status.Refused (refused)))))))
| _ -> (((raise (Run_status.Refused (refused))))))
end);
!coordinates))
end

let numbers_given (arguments : Builtin_arguments.t) ~count:(count) ~call:(call) : float Rlist.t =
begin
let got = ref (Rlist.empty) in
let i = (0) in
let ok = ref (true) in
let rec loop_1 i =
(if (U64.is_lt (i) (count)) then (begin
(match (Builtin_arguments.at arguments i) with
| Heap.Number (number) -> (begin
got := (Rlist.append (!got) (number));
()
end)
| _ -> (begin
ok := false;
()
end));
let i = ((i) + (1)) in
(loop_1 (i))
end)
else ((if !ok then (begin
!got
end)
else (begin
(raise (Run_status.Refused (Run_status.Unsupported (("unsupported: " ^ (call) ^ " of anything but numbers")))))
end))))
in
loop_1 i
end

let optional_number (arguments : Builtin_arguments.t) ~position:(position) ~default:(default) ~name:(name) : float =
(match (Builtin_arguments.at arguments position) with
| Heap.Number (number) -> (number)
| Heap.Undefined -> (default)
| _ -> ((raise (Run_status.Refused (Run_status.Unsupported (("unsupported: " ^ (name) ^ " of anything but a number there")))))))

(* port-suspect 4 long-function: 92 lines (Roc line 133) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: effect_of paint ~arguments ~store (Roc line 133) *)
let effect_of (paint : Heap.paint) (({ arguments = arguments; store = store; _ } : given) : given) : (effect_, Run_status.refusal) result =
(match ((match paint with
| Heap.Background -> (Background ((color_at (arguments) ~position:(0) ~name:("background"))))
| Heap.Fill -> (Fill ((color_at (arguments) ~position:(0) ~name:("fill"))))
| Heap.No_fill -> (No_fill)
| Heap.Stroke -> ((let evaluated_1 = (color_at (arguments) ~position:(0) ~name:("stroke")) in
let evaluated_2 = (optional_number (arguments) ~position:(1) ~default:(1.0) ~name:("stroke")) in
(Stroke { color = evaluated_1; width = evaluated_2 })))
| Heap.No_stroke -> (No_stroke)
| Heap.Line -> (begin
let n = (numbers_given (arguments) ~count:(4) ~call:("line(x1, y1, x2, y2)")) in
(let evaluated_1 = (at (n) (0)) in
let evaluated_2 = (at (n) (1)) in
let evaluated_3 = (at (n) (2)) in
let evaluated_4 = (at (n) (3)) in
(Line { x1 = evaluated_1; y1 = evaluated_2; x2 = evaluated_3; y2 = evaluated_4 }))
end)
| Heap.Rect -> (begin
let n = (numbers_given (arguments) ~count:(4) ~call:("rect(x, y, w, h)")) in
(let evaluated_1 = (at (n) (0)) in
let evaluated_2 = (at (n) (1)) in
let evaluated_3 = (at (n) (2)) in
let evaluated_4 = (at (n) (3)) in
(Rect { x = evaluated_1; y = evaluated_2; w = evaluated_3; h = evaluated_4 }))
end)
| Heap.Circle -> (begin
let n = (numbers_given (arguments) ~count:(3) ~call:("circle(x, y, r)")) in
(let evaluated_1 = (at (n) (0)) in
let evaluated_2 = (at (n) (1)) in
let evaluated_3 = (at (n) (2)) in
(Circle { x = evaluated_1; y = evaluated_2; r = evaluated_3 }))
end)
| Heap.Ellipse -> (begin
let n = (numbers_given (arguments) ~count:(4) ~call:("ellipse(x, y, rx, ry)")) in
(let evaluated_1 = (at (n) (0)) in
let evaluated_2 = (at (n) (1)) in
let evaluated_3 = (at (n) (2)) in
let evaluated_4 = (at (n) (3)) in
(Ellipse { x = evaluated_1; y = evaluated_2; rx = evaluated_3; ry = evaluated_4 }))
end)
| Heap.Polygon -> (Polygon ((corners (store) (arguments))))
| Heap.Words -> (begin
let words = (match (Builtin_arguments.at arguments 0) with
| Heap.Text (text) -> ((Text_value.to_string (text)))
| Heap.Number (number) -> ((Number_text.number_text (number)))
| _ -> (((raise (Run_status.Refused (Run_status.Unsupported ("unsupported: text(words, x, y, size) of words that are not a string or a number"))))))) in
let n = (numbers_given ((Builtin_arguments.of_values (Builtin_arguments.values_from arguments 1))) ~count:(2) ~call:("text(words, x, y, size)")) in
(let evaluated_2 = (at (n) (0)) in
let evaluated_3 = (at (n) (1)) in
let evaluated_4 = (optional_number (arguments) ~position:(3) ~default:(16.0) ~name:("text")) in
(Words { text = words; x = evaluated_2; y = evaluated_3; size = evaluated_4 }))
end))) with value -> Ok value | exception Run_status.Refused error -> Error error)

let normal_heading (degrees : float) : float =
(F64.minus (degrees) ((F64.times (360.0) ((F64.div_floor_by (degrees) (360.0))))))

let direction (heading : float) : direction_result =
(if (F64.is_eq (heading) (0.0)) then (begin
({ sin = 0.0; cos = 1.0 } : direction_result)
end)
else ((if (F64.is_eq (heading) (90.0)) then (begin
({ sin = 1.0; cos = 0.0 } : direction_result)
end)
else ((if (F64.is_eq (heading) (180.0)) then (begin
({ sin = 0.0; cos = -1.0 } : direction_result)
end)
else ((if (F64.is_eq (heading) (270.0)) then (begin
({ sin = -1.0; cos = 0.0 } : direction_result)
end)
else (begin
let radians = (F64.div_by ((F64.times (heading) (3.141592653589793))) (180.0)) in
(let evaluated_1 = (F64.sin (radians)) in
let evaluated_2 = (F64.cos (radians)) in
({ sin = evaluated_1; cos = evaluated_2 } : direction_result))
end))))))))

let went (turtle : turtle) (
(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 374) *)

(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 374) *)
to_ : went_argument) : moved =
begin
let drawn = (match (turtle).pen with
| Down -> (Some ((Line { x1 = (turtle : turtle).x; y1 = (turtle : turtle).y; x2 = (to_ : went_argument).x; y2 = (to_ : went_argument).y })))
| Up -> (None)) in
({ turtle = ({ (turtle) with x = (to_ : went_argument).x; y = (to_ : went_argument).y } : turtle); drawn = drawn } : moved)
end

let walked (turtle : turtle) (distance : float) : moved =
begin
let ({ sin = sin; cos = cos; _ } : direction_result) = (direction ((turtle).heading)) in
(went (turtle) ((let evaluated_1 = (F64.plus ((turtle : turtle).x) ((F64.times (distance) (sin)))) in
let evaluated_2 = (F64.minus ((turtle : turtle).y) ((F64.times (distance) (cos)))) in
({ x = evaluated_1; y = evaluated_2 } : went_argument))))
end

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: moved turtle ~move ~arguments (Roc line 344) *)
let moved (turtle : turtle) (({ move = move; arguments = arguments; _ } : moved_argument) : moved_argument) : (moved, Run_status.refusal) result =
(match ((match move with
| Heap.Forward -> (begin
let n = (numbers_given (arguments) ~count:(1) ~call:("forward(distance)")) in
(walked (turtle) ((at (n) (0))))
end)
| Heap.Back -> (begin
let n = (numbers_given (arguments) ~count:(1) ~call:("back(distance)")) in
(walked (turtle) ((F64.negate ((at (n) (0))))))
end)
| Heap.Turn -> (begin
let n = (numbers_given (arguments) ~count:(1) ~call:("turn(degrees)")) in
let heading = (normal_heading ((F64.plus ((turtle).heading) ((at (n) (0)))))) in
({ turtle = ({ (turtle) with heading = heading } : turtle); drawn = None } : moved)
end)
| Heap.Pen_up -> (({ turtle = ({ (turtle) with pen = Up } : turtle); drawn = None } : moved))
| Heap.Pen_down -> (({ turtle = ({ (turtle) with pen = Down } : turtle); drawn = None } : moved))
| Heap.Goto -> (begin
let n = (numbers_given (arguments) ~count:(2) ~call:("goto(x, y)")) in
(went (turtle) ((let evaluated_1 = (at (n) (0)) in
let evaluated_2 = (at (n) (1)) in
({ x = evaluated_1; y = evaluated_2 } : went_argument))))
end))) with value -> Ok value | exception Run_status.Refused error -> Error error)

let escaped (text : Rstr.t) : Rstr.t =
begin
let bytes = ref (Rlist.empty) in
Rlist.iter ((Rstr.to_utf8 (text))) (fun byte ->
begin
(if (U8.is_eq (byte) (92 (* '\\' *))) then (begin
bytes := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 444) *)
(Rlist.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 444) *)
(Rlist.append (!bytes) (92 (* '\\' *)))) (92 (* '\\' *)));
()
end)
else ((if (U8.is_eq (byte) (10 (* '\n' *))) then (begin
bytes := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 446) *)
(Rlist.append (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 446) *)
(Rlist.append (!bytes) (92 (* '\\' *)))) (110 (* 'n' *)));
()
end)
else (begin
bytes := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 448) *)
(Rlist.append (!bytes) (byte));
()
end))))
end);

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 451) *)
(match (Rstr.from_utf8 (!bytes)) with Ok value -> value | Error _ -> (Crash.crash "Canvas.escaped: a backslash and an n keep UTF-8 whole"))
end

let number_words (values : float Rlist.t) : Rstr.t =
(Rstr.join_with ((Rlist.map (values) (Number_text.number_text))) (" "))

let line_of (
(* port-suspect 1 keyword-rename: effect is an OCaml keyword (Roc line 417) *)
effect_ : effect_) : Rstr.t =
(match effect_ with
| Log (text) -> (("log " ^ ((escaped (text)))))
| Background (color) -> (("background " ^ (color)))
| Fill (color) -> (("fill " ^ (color)))
| No_fill -> ("noFill")
| Stroke { color = color; width = width; _ } -> (("stroke " ^ ((number_words ((Rlist.of_list [ width ])))) ^ " " ^ (color)))
| No_stroke -> ("noStroke")
| Line { x1 = x1; y1 = y1; x2 = x2; y2 = y2; _ } -> (("line " ^ ((number_words ((Rlist.of_list [ x1; y1; x2; y2 ]))))))
| Rect { x = x; y = y; w = w; h = h; _ } -> (("rect " ^ ((number_words ((Rlist.of_list [ x; y; w; h ]))))))
| Circle { x = x; y = y; r = r; _ } -> (("circle " ^ ((number_words ((Rlist.of_list [ x; y; r ]))))))
| Ellipse { x = x; y = y; rx = rx; ry = ry; _ } -> (("ellipse " ^ ((number_words ((Rlist.of_list [ x; y; rx; ry ]))))))
| Polygon (coordinates) -> (("polygon " ^ ((number_words (coordinates)))))
| Words { text = text; x = x; y = y; size = size; _ } -> (begin
let place = (number_words ((Rlist.of_list [ x; y; size ]))) in
("text " ^ (place) ^ " " ^ ((escaped (text))))
end))
