(* The ops Compile emits for one function, as a rope (emitted_ops.mli). *)

open Roc

type emitted = Do of Bytecode.op | Exit of int | Next of int | Short

type t =
  | Empty
  | One of emitted
  | Join of { left : t; right : t; length : int }
  | Breakable of { body : t; length : int; offset : int; exit : int; next : int option; target : int }
  | Chain of { body : t; length : int }

let empty = Empty

let len = function
  | Empty -> 0
  | One _ -> 1
  | Join { length; _ } | Breakable { length; _ } | Chain { length; _ } -> length

let is_empty rope = len rope = 0

let concat left right =
  match (left, right) with
  | Empty, _ -> right
  | _, Empty -> left
  | _ -> Join { left; right; length = len left + len right }

let append rope item = concat rope (One item)

let of_list items = List.fold_left append Empty items

let resolved_breakable body ~offset ~exit ~next ~target = Breakable { body; length = len body; offset; exit; next; target }

let resolved_chain body = Chain { body; length = len body }

let first_items rope n =
  let pending = Stack.create () in
  Stack.push rope pending;
  let taken = ref [] in
  let count = ref 0 in
  while !count < n && not (Stack.is_empty pending) do
    match Stack.pop pending with
    | Empty -> ()
    | One item ->
        taken := item :: !taken;
        incr count
    | Join { left; right; _ } ->
        Stack.push right pending;
        Stack.push left pending
    | Breakable { body; _ } | Chain { body; _ } -> Stack.push body pending
  done;
  List.rev !taken

(* The jump from the op at [from] to the op at [to_]: forward a Jump, else a
   Loop back. *)
let jump_to (from : int) (to_ : int) : Bytecode.op =
  if U64.is_gt to_ from then Bytecode.Jump (U64.minus (U64.minus to_ from) 1) else Bytecode.Loop (U64.minus (U64.plus from 1) to_)

(* Where a breakable's break and continue land, as positions in the
   finished ops. *)
type landing = { exit_at : int; next_at : int option }

(* The walk's work: a rope to emit, or a wrapper's end to close. *)
type step = Visit of t | Close_breakable of { target : int; outer : landing option } | Close_chain

let finished rope =
  let out = ref Rlist.empty in
  (* Each open breakable's landing by its target: the innermost of a target
     wins, and closing it restores the one outside. *)
  let landings : (int, landing) Hashtbl.t = Hashtbl.create 8 in
  (* The open chains' ends, innermost first. *)
  let chain_ends = ref [] in
  let pending = Stack.create () in
  Stack.push (Visit rope) pending;
  while not (Stack.is_empty pending) do
    match Stack.pop pending with
    | Visit Empty -> ()
    | Visit (One item) ->
        let at = Rlist.len !out in
        let op =
          match item with
          | Do op -> op
          | Exit target -> (
              match Hashtbl.find_opt landings target with
              | Some landing -> jump_to at landing.exit_at
              | None -> Crash.crash "Compile.finished_ops: a breakable resolves every break and continue inside it")
          | Next target -> (
              match Hashtbl.find_opt landings target with
              | Some { next_at = Some start; _ } -> jump_to at start
              | Some { next_at = None; _ } -> Crash.crash "Compile.resolved: a continue names a loop"
              | None -> Crash.crash "Compile.finished_ops: a breakable resolves every break and continue inside it")
          | Short -> (
              match !chain_ends with
              | end_at :: _ -> Bytecode.Short_if_nullish (U64.minus (U64.minus end_at at) 1)
              | [] -> Crash.crash "Compile.finished_ops: a chain resolves every optional link inside it")
        in
        out := Rlist.append !out op
    | Visit (Join { left; right; _ }) ->
        Stack.push (Visit right) pending;
        Stack.push (Visit left) pending
    | Visit (Breakable { body; offset; exit; next; target; _ }) ->
        (* The frame [offset], [exit] and [next] count in starts where the
           body's first op lands, less [offset]. *)
        let origin = Rlist.len !out - offset in
        Stack.push (Close_breakable { target; outer = Hashtbl.find_opt landings target }) pending;
        Hashtbl.replace landings target { exit_at = origin + exit; next_at = Option.map (fun start -> origin + start) next };
        Stack.push (Visit body) pending
    | Close_breakable { target; outer = Some landing } -> Hashtbl.replace landings target landing
    | Close_breakable { target; outer = None } -> Hashtbl.remove landings target
    | Visit (Chain { body; length }) ->
        chain_ends := (Rlist.len !out + length) :: !chain_ends;
        Stack.push Close_chain pending;
        Stack.push (Visit body) pending
    | Close_chain -> chain_ends := List.tl !chain_ends
  done;
  !out
