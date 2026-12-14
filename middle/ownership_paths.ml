(* What a way through the program knows for the ownership rules:
   ownership_paths.mli says what each part is. Roc oracle:
   KavaOwnershipPaths and KavaOwnershipTypes. *)

module Int_map = Map.Make (Int)
module Int_set = Set.Make (Int)

type status = Live | Spent of int | Maybe_spent of int
type container = { name : string; binding : Binding.t }
type mode = Plain | Owned | Owned_const | In_out | Lent_parameter | Part of container
type owner = Top_level | In_function of Ast.function_number
type tracked = { binding : Binding.t; name : string; mode : mode; status : status; owner : owner; shape : Kava_types.shape option }

(* By binding id: a path holds each variable once. *)
type path = tracked Int_map.t

let empty_path = Int_map.empty

type scope = { base : Binding.t; count : int }
type callee = { name : string; holds : Ownership_facts.parameter_hold list }

(* A list grown at its end, held newest first with its length, so a pass
   can go back to an earlier length and a suffix can be read. *)
type 'a appender = { mutable newest_first : 'a list; mutable length : int }

let appender () = { newest_first = []; length = 0 }

let push appender item =
  appender.newest_first <- item :: appender.newest_first;
  appender.length <- appender.length + 1

let truncate appender length =
  let rec drop items n = if n <= 0 then items else match items with [] -> [] | _ :: rest -> drop rest (n - 1) in
  appender.newest_first <- drop appender.newest_first (appender.length - length);
  appender.length <- min length appender.length

let in_order appender = List.rev appender.newest_first

(* The items pushed since the appender held [length], in order. *)
let since appender length =
  let rec take items n kept = if n <= 0 then kept else match items with [] -> kept | item :: rest -> take rest (n - 1) (item :: kept) in
  take appender.newest_first (appender.length - length) []

(* The variables of outer functions one function's body uses: in order, and
   each once. *)
type captured_frame = { used : Binding.t appender; seen : (int, unit) Hashtbl.t }

type gathered = {
  facts : Ownership_facts.facts;
  moves : Lexer.source_position appender;
  appends : Ownership_facts.append appender;
  appended : (int * int, unit) Hashtbl.t;
  takes : Ownership_facts.take appender;
  spent : tracked appender;
  callees : (int, callee) Hashtbl.t;
  matched : (int, unit) Hashtbl.t;
  mutable captured_frames : captured_frame list;
  (* Each binding's scope's base, filled as each scope is entered. *)
  scope_bases : Binding.t option array;
}

type walk = { gathered : gathered; function_scope : owner; open_scopes : Int_set.t }
type flow = { path : path; walk : walk }
type jump_kind = Breaks | Continues
type jump = { kind : jump_kind; label : Ast.label option; path : path }
type out = { falls : path option; jumps : jump list }
type pass = { leaving_paths : path list; back_paths : path list; out : out }

let captured_frame () = { used = appender (); seen = Hashtbl.create 8 }

let started facts ~binding_count =
  let gathered =
    { facts; moves = appender (); appends = appender (); appended = Hashtbl.create 16; takes = appender (); spent = appender ();
      callees = Hashtbl.create 16; matched = Hashtbl.create 16; captured_frames = [ captured_frame () ];
      scope_bases = Array.make binding_count None }
  in
  { gathered; function_scope = Top_level; open_scopes = Int_set.empty }

let facts walk = walk.gathered.facts

(* A scope that declares no name holds no binding, and its base may be the
   next scope's (F7), so only a scope with names is noted open: a base is
   then its first binding's id, which no other scope shares. *)
let scope_entered walk scope =
  if scope.count = 0 then walk
  else begin
    let base = Binding.to_int scope.base in
    for id = base to base + scope.count - 1 do
      walk.gathered.scope_bases.(id) <- Some scope.base
    done;
    { walk with open_scopes = Int_set.add base walk.open_scopes }
  end

let in_function walk number = { walk with function_scope = In_function number }

let tracked path binding = Int_map.find_opt (Binding.to_int binding) path
let with_tracked path (tracked : tracked) = Int_map.add (Binding.to_int tracked.binding) tracked path

(* KavaOwnershipPaths.status_join, case for case. *)
let status_join one other =
  match (one, other) with
  | Live, Live -> Live
  | Spent line, Spent _ -> Spent line
  | Maybe_spent line, _ -> Maybe_spent line
  | _, Maybe_spent line -> Maybe_spent line
  | Spent line, Live -> Maybe_spent line
  | Live, Spent line -> Maybe_spent line

let join (one : path) (other : path) : path =
  Int_map.merge
    (fun _ mine theirs ->
      match (mine, theirs) with
      | Some (mine : tracked), Some (theirs : tracked) -> Some { mine with status = status_join mine.status theirs.status }
      | Some mine, None -> Some { mine with status = status_join mine.status Live }
      | None, Some theirs -> Some { theirs with status = status_join Live theirs.status }
      | None, None -> None)
    one other

let join_all first others = List.fold_left join first others

let join_falls paths = match paths with [] -> None | first :: others -> Some (join_all first others)

let is_same one other : bool = Int_map.equal (fun (mine : tracked) (theirs : tracked) -> mine.status = theirs.status) one other

let prune path scope =
  let base = Binding.to_int scope.base in
  let rec drop path id = if id >= base + scope.count then path else drop (Int_map.remove id path) (id + 1) in
  drop path base

let prune_out out scope =
  { falls = Option.map (fun path -> prune path scope) out.falls;
    jumps = Long_lists.map (fun (jump : jump) -> { jump with path = prune jump.path scope }) out.jumps }

let falling (flow : flow) = { falls = Some flow.path; jumps = [] }

let next_flow out walk : flow option = match out.falls with Some path -> Some { path; walk } | None -> None

let spend (flow : flow) (tracked : tracked) ~line : flow =
  let spent = { tracked with status = Spent line } in
  push flow.walk.gathered.spent spent;
  { flow with path = with_tracked flow.path spent }

let renew path binding = match tracked path binding with Some tracked -> with_tracked path { tracked with status = Live } | None -> path

let either (one : flow) (other : flow) : flow = { other with path = join one.path other.path }

let falls_paths out = match out.falls with Some path -> [ path ] | None -> []

let is_loop_jump labels (jump : jump) : bool = match jump.label with None -> true | Some label -> List.mem label labels

let is_loop_continue labels (jump : jump) : bool = jump.kind = Continues && is_loop_jump labels jump

let continue_paths labels jumps = Long_lists.map (fun (jump : jump) -> jump.path) (List.filter (is_loop_continue labels) jumps)

let jumps_kept labels jumps = List.filter (fun jump -> not (is_loop_continue labels jump)) jumps

(* A head only rises, so it settles; 16 rounds is the Roc's bound. *)
let loop_rounds_bound = 16

let loop_out ~(entry : flow) ~labels ~pass =
  let gathered = entry.walk.gathered in
  let moves_before = gathered.moves.length and takes_before = gathered.takes.length in
  let rec round head rounds =
    if rounds >= loop_rounds_bound then invalid_arg "Ownership_paths.loop_out: a head settles, as a state only rises";
    truncate gathered.moves moves_before;
    truncate gathered.takes takes_before;
    let walked = pass ({ entry with path = head } : flow) in
    let next = join_all entry.path (Long_lists.append walked.back_paths (continue_paths labels walked.out.jumps)) in
    if is_same next head then begin
      let is_break (jump : jump) : bool = jump.kind = Breaks && is_loop_jump labels jump in
      let breaks = Long_lists.map (fun (jump : jump) -> jump.path) (List.filter is_break walked.out.jumps) in
      let outer = List.filter (fun jump -> not (is_loop_jump labels jump)) walked.out.jumps in
      { falls = join_falls (Long_lists.append walked.leaving_paths breaks); jumps = outer }
    end
    else round next (rounds + 1)
  in
  round entry.path 0

let spent_count walk = walk.gathered.spent.length

let caught_path ~tried ~(flow : flow) ~spent_before =
  let ways_out = Long_lists.append (falls_paths tried) (Long_lists.map (fun (jump : jump) -> jump.path) tried.jumps) in
  let joined = join_all flow.path ways_out in
  let gathered = flow.walk.gathered in
  List.fold_left
    (fun path (spent : tracked) ->
      let line = match spent.status with Spent at | Maybe_spent at -> at | Live -> invalid_arg "Ownership_paths.caught_path: a variable spent is live" in
      let is_open : bool =
        match gathered.scope_bases.(Binding.to_int spent.binding) with
        | Some base -> Int_set.mem (Binding.to_int base) flow.walk.open_scopes
        | None -> false
      in
      if is_open then
        with_tracked path { spent with status = Maybe_spent line }
      else path)
    joined (since gathered.spent spent_before)

let add_move walk position = push walk.gathered.moves position

let add_append walk (made : Ownership_facts.append) =
  (* The key is the whole append, both its places, so a key met again is
     the same append met again (a loop's body is walked twice), never
     another node's overwriting it: kept once, as the Roc's dedup. *)
  let key = (made.name.offset, made.operator.offset) in
  if not (Hashtbl.mem walk.gathered.appended key) then begin
    Hashtbl.add walk.gathered.appended key ();
    push walk.gathered.appends made
  end

let add_take walk take = push walk.gathered.takes take

let found walk : Ownership_facts.found =
  let takes = in_order walk.gathered.takes in
  { moves = in_order walk.gathered.moves; appends = in_order walk.gathered.appends; takes }

let add_callee walk binding callee = Hashtbl.replace walk.gathered.callees (Binding.to_int binding) callee
let callee walk binding = Hashtbl.find_opt walk.gathered.callees (Binding.to_int binding)
let add_matched walk offset = Hashtbl.replace walk.gathered.matched offset ()
let is_matched walk offset : bool = Hashtbl.mem walk.gathered.matched offset

let capture walk binding =
  match walk.gathered.captured_frames with
  | frame :: _ ->
    let id = Binding.to_int binding in
    if not (Hashtbl.mem frame.seen id) then begin
      Hashtbl.add frame.seen id ();
      push frame.used binding
    end
  | [] -> invalid_arg "Ownership_paths.capture: the top level's frame is always open"

let captures_entered walk = walk.gathered.captured_frames <- captured_frame () :: walk.gathered.captured_frames

let captures_left walk =
  match walk.gathered.captured_frames with
  | frame :: (_ :: _ as outer) ->
    walk.gathered.captured_frames <- outer;
    in_order frame.used
  | _ -> invalid_arg "Ownership_paths.captures_left: no function's frame is open"
