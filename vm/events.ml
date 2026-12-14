(* Cut over from the transpiler's output for js/roc/Events.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type repeat = Once | Every of float

type happening = Timed of { timer : int; callback : Heap.value; every : repeat } | Framed of Heap.closure * int | Clicked of float * float | Collected of Canvas.sweep

type event = { due : float; order : int; site : Lexer.source_position; happening : happening }

type queue_firing = 
(* port-suspect 2 anonymous-union-type: named for the union in Queue's field firing (Roc line 61) *)
Firing of int | Cleared | Idle

type with_click_handler_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_click_handler takes as argument (Roc line 232) *)
{ handler : Heap.value; site : Lexer.source_position }

type queue_on_click = 
(* port-suspect 2 anonymous-union-type: named for the union in Queue's field on_click (Roc line 62) *)
Handler of with_click_handler_argument | No_handler

type queue = { clock : float; pending_events : event Rlist.t; made : int; firing : queue_firing; on_click : queue_on_click; on_collect : queue_on_click }

type with_event_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_event takes as argument (Roc line 94) *)
{ due : float; site : Lexer.source_position; happening : happening }

type earliest_result = 
(* port-suspect 2 anonymous-union-type: named for the union earliest takes as result (Roc line 136) *)
int option

type is_sooner_argument = 
(* port-suspect 2 anonymous-record-type: named for the record is_sooner takes as argument (Roc line 160) *)
{ due : float; order : int }

type timer_requested_queued = 
(* port-suspect 2 anonymous-union-type: named for the union timer_requested takes as queued (Roc line 285) *)
with_event_argument option

type timer_requested_result = 
(* port-suspect 2 anonymous-record-type: named for the record timer_requested takes as result (Roc line 285) *)
{ machine : Value_rules.machine; value : Heap.value; queued : timer_requested_queued }

type timer_requested_repeats = 
(* port-suspect 2 anonymous-union-type: named for the union timer_requested takes as repeats (Roc line 280) *)
Once | Repeating

type timer_requested_argument = 
(* port-suspect 2 anonymous-record-type: named for the record timer_requested takes as argument (Roc line 279) *)
{ repeats : timer_requested_repeats; arguments : Heap.value Rlist.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 282) *)
at : Lexer.source_position; timer : int; clock : float }

type timer_named_result = 
(* port-suspect 2 anonymous-union-type: named for the union timer_named takes as result (Roc line 330) *)
int option

let rec queue_on_click_is_eq (a : queue_on_click) (b : queue_on_click) =
match (a, b) with
| Handler (x1), Handler (y1) -> with_click_handler_argument_is_eq x1 y1
| No_handler, No_handler -> true
| _ -> false

and with_click_handler_argument_is_eq (a : with_click_handler_argument) (b : with_click_handler_argument) =
Value_rules.is_strictly_equal a.handler b.handler
(* Two sites are equal at the same line and column, as Roc's derived
   equality on a token place reads them (the offset is not compared). *)
&& U64.is_eq (a.site : Lexer.source_position).line (b.site : Lexer.source_position).line
&& U64.is_eq (a.site : Lexer.source_position).column (b.site : Lexer.source_position).column

let at_start : queue = ({ clock = 0.0; pending_events = Rlist.empty; made = 0; firing = Idle; on_click = No_handler; on_collect = No_handler } : queue)

let callback_limit : int = 100000

let frame_time (number : int) : float =
(let evaluated_1 = (U64.to_f64 (number)) in
let evaluated_2 = (U64.to_f64 (Canvas.frames_per_second)) in
(F64.div_by (evaluated_1) (evaluated_2)))

let frame_due (number : int) : float =
(F64.times ((frame_time (number))) (1000.0))

(* port-suspect 2 record-as-named-arguments: 6 callers, not all literals; reads every field; suggested: with_event events ~due ~site ~happening (Roc line 99) *)
let with_event (events : queue) (({ due = due; site = site; happening = happening; _ } : with_event_argument) : with_event_argument) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = on_collect; _ } : queue) = events in
({ clock = clock; pending_events = (Rlist.append (pending_events) (({ due = due; order = made; site = site; happening = happening } : event))); made = (U64.plus (made) (1)); firing = firing; on_click = on_click; on_collect = on_collect } : queue)
end

let with_clock_at (events : queue) (time : float) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = on_collect; _ } : queue) = events in
({ clock = (if (F64.is_gt (time) (clock)) then (begin
time
end)
else (begin
clock
end)); pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = on_collect } : queue)
end

let is_sooner (event : event) ~due:(due) ~order:(order) : bool =
(((F64.is_lt ((event : event).due) (due))) || ((((F64.is_eq ((event : event).due) (due))) && ((U64.is_lt ((event : event).order) (order))))))

let earliest (pending_events : event Rlist.t) (until : float) : earliest_result =
begin
let best = ref (None) in
let best_due = ref (0.0) in
let best_order = ref (0) in
let i = ref (0) in
Rlist.iter (pending_events) (fun event ->
begin
(if (F64.is_lte ((event : event).due) (until)) then (begin
let better = (match !best with
| None -> (true)
| Some (_) -> ((is_sooner (event) ~due:(!best_due) ~order:(!best_order)))) in
(if better then (begin
best := Some (!i);
best_due := (event : event).due;
best_order := (event : event).order;
()
end))
end));
i := ((!i) + (1));
()
end);
!best
end

let with_event_taken (events : queue) (index : int) (due : float) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = on_collect; _ } : queue) = events in
({ clock = (if (F64.is_gt (due) (clock)) then (begin
due
end)
else (begin
clock
end)); pending_events = (Rlist.drop_at (pending_events) (index)); made = made; firing = firing; on_click = on_click; on_collect = on_collect } : queue)
end

let with_firing (events : queue) (now_firing : queue_firing) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = _; on_click = on_click; on_collect = on_collect; _ } : queue) = events in
({ clock = clock; pending_events = pending_events; made = made; firing = now_firing; on_click = on_click; on_collect = on_collect } : queue)
end

let without_timer (events : queue) (timer : int) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = on_collect; _ } : queue) = events in
(let evaluated_2 = (Rlist.keep_if (pending_events) ((fun event ->
(match (event : event).happening with
| Timed { timer = queued; callback = _; every = _; _ } -> (not (U64.is_eq (queued) (timer)))
| _ -> (true))))) in
let evaluated_4 = (if ((firing) = (Firing (timer))) then (begin
Cleared
end)
else (begin
firing
end)) in
({ clock = clock; pending_events = evaluated_2; made = made; firing = evaluated_4; on_click = on_click; on_collect = on_collect } : queue))
end

let with_click_handler (events : queue) (handling : with_click_handler_argument) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = _; on_collect = on_collect; _ } : queue) = events in
({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = Handler (handling); on_collect = on_collect } : queue)
end

let with_collect_handler (events : queue) (handling : with_click_handler_argument) : queue =
begin
let ({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = _; _ } : queue) = events in
({ clock = clock; pending_events = pending_events; made = made; firing = firing; on_click = on_click; on_collect = Handler (handling) } : queue)
end

let timer_refused (machine : Value_rules.machine) (why : Rstr.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 342) *)
at : Lexer.source_position) : timer_requested_result =
({ machine = (Value_rules.with_fault (machine) (("unsupported: " ^ (why) ^ ((Value_rules.line_note (at)))))); value = Heap.Undefined; queued = None } : timer_requested_result)

let timer_requested (machine : Value_rules.machine) (({ repeats = repeats; arguments = arguments; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 286) *)
at; timer = timer; clock = clock; _ } : timer_requested_argument) : timer_requested_argument) : timer_requested_result =
begin
let name = (match repeats with
| Once -> ("setTimeout")
| Repeating -> ("setInterval")) in
let callback = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 291) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined) in
let delay = (match (Rlist.get (arguments) (1)) with
| Ok (Heap.Number (ms)) -> (Some ((if (((F64.is_gte (ms) (1.0))) && ((F64.is_lte (ms) (2147483647.0)))) then (begin
ms
end)
else (begin
1.0
end))))
| (Ok (Heap.Undefined) | Error (Out_of_bounds)) -> (Some (1.0))
| Ok (_) -> (None)) in
(if (not ((Value_rules.is_callable ((machine : Value_rules.machine).cells) (callback)))) then (begin
(timer_refused (machine) (((name) ^ "(callback, ms) of a callback that is not a function")) (at))
end)
else ((if (U64.is_gt ((Rlist.len (arguments))) (2)) then (begin
(timer_refused (machine) (((name) ^ "'s arguments after the delay")) (at))
end)
else (begin
(match delay with
| Some (ms) -> (begin
let every = (match repeats with
| Once -> ((Once : repeat))
| Repeating -> (Every (ms))) in
let ({ machine = made; value = handle; _ } : Value_rules.got) = (Value_rules.alloc (machine) (Heap.Timer_handle (timer))) in
let event = ({ due = (F64.plus (clock) (ms)); site = at; happening = (Timed { timer = timer; callback = callback; every = every }) } : with_event_argument) in
({ machine = made; value = handle; queued = Some (event) } : timer_requested_result)
end)
| None -> ((timer_refused (machine) (((name) ^ "(callback, ms) of a delay that is not a number")) (at))))
end))))
end

let timer_named (cells : Heap.cell Rlist.t) (arguments : Heap.value Rlist.t) : timer_named_result =
(match (Rlist.first (arguments)) with
| Ok (Heap.Reference (id)) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Timer_handle (number) -> (Some (number))
| _ -> (None)))
| _ -> (None))
