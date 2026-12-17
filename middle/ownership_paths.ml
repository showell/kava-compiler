(* What a way through the program knows for the ownership rules:
   ownership_paths.mli says what each part is. Roc oracle:
   KavaOwnershipPaths and KavaOwnershipTypes. *)

module Int_set = Set.Make (Int)

type status = Live | Spent of int | Maybe_spent of int
type container = { name : string; binding : Binding.t }
type mode = Plain | Owned | Owned_const | In_out | Lent_parameter | Part of container
type owner = Top_level | In_function of Ast.function_number
type tracked = { binding : Binding.t; name : string; mode : mode; status : status; owner : owner; shape : Kava_types.shape option }

(* By binding id: a path holds each variable once. A little-endian
   Patricia tree (Okasaki and Gill, "Fast Mergeable Integer Maps"): its
   shape is its ids' alone, and a change copies only the way down to its
   leaf, so two paths grown from one share, physically, every subtree
   neither changed, and a join or a comparison passes such a subtree at
   once: a join costs what changed since the ways parted, not the whole
   path. A branch splits on [bit], the lowest bit its two sides differ in,
   above the [prefix] bits they share; neither side is ever Empty. *)
type path = Empty | Leaf of int * tracked | Branch of { prefix : int; bit : int; zero : path; one : path }

(* Whether a type's values are never changed in place: a number, a string,
   a boolean or a bigint (the one home; Ownership_holds and Ownership_names
   read it). *)
let is_value (shape : Kava_types.shape option) : bool = match shape with Some known -> Kava_types.is_value known | None -> false

let empty_path = Empty
let is_zero_bit id bit : bool = id land bit = 0
let prefix_below id bit = id land (bit - 1)
let has_prefix id prefix bit : bool = prefix_below id bit = prefix

(* Two non-empty trees whose prefixes differ, under one new branch. *)
let branch_of_two prefix_a a prefix_b b =
  let differing = prefix_a lxor prefix_b in
  let bit = differing land -differing in
  let prefix = prefix_below prefix_a bit in
  if is_zero_bit prefix_a bit then Branch { prefix; bit; zero = a; one = b } else Branch { prefix; bit; zero = b; one = a }

(* A branch with its sides, [kept] itself when they are its own. *)
let branch_rebuilt kept prefix bit zero one =
  match (kept, zero, one) with
  | Branch k, _, _ when k.zero == zero && k.one == one -> kept
  | _, Empty, side | _, side, Empty -> side
  | _ -> Branch { prefix; bit; zero; one }

let tree_prefix tree = match tree with Leaf (id, _) -> id | Branch { prefix; _ } -> prefix | Empty -> invalid_arg "Ownership_paths.tree_prefix: an empty tree"

let rec found_tracked id tree =
  match tree with
  | Empty -> None
  | Leaf (held, tracked) -> if held = id then Some tracked else None
  | Branch { bit; zero; one; _ } -> found_tracked id (if is_zero_bit id bit then zero else one)

let rec with_id id (tracked : tracked) tree =
  match tree with
  | Empty -> Leaf (id, tracked)
  | Leaf (held, _) -> if held = id then Leaf (id, tracked) else branch_of_two id (Leaf (id, tracked)) held tree
  | Branch { prefix; bit; zero; one } ->
    if not (has_prefix id prefix bit) then branch_of_two id (Leaf (id, tracked)) prefix tree
    else if is_zero_bit id bit then branch_rebuilt tree prefix bit (with_id id tracked zero) one
    else branch_rebuilt tree prefix bit zero (with_id id tracked one)

let rec without_id id tree =
  match tree with
  | Empty -> Empty
  | Leaf (held, _) -> if held = id then Empty else tree
  | Branch { prefix; bit; zero; one } ->
    if not (has_prefix id prefix bit) then tree
    else if is_zero_bit id bit then branch_rebuilt tree prefix bit (without_id id zero) one
    else branch_rebuilt tree prefix bit zero (without_id id one)

type scope = { base : Binding.t; count : int }
type callee = {
  name : string;
  holds : Ownership_facts.parameter_hold list;
  shapes : Kava_types.shape option list;
  result : Ownership_facts.result;
  signed : Kava_types.shape option list option;  (* the written parameters' types, when the function has a signature *)
}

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
  classes : Ownership_classes.t;
  (* Each for-of loop's item, by its binding's id: the loop's iterable as
     written, for A1's messages. *)
  loop_items : (int, Ast.expression) Hashtbl.t;
  (* Every function's parameters' variables, by id, for A1's fixes. *)
  parameters : (int, unit) Hashtbl.t;
  (* Each variable's type as declared, or as an array literal of numbers or
     of strings starts it, by id, for A4. *)
  declared_shapes : (int, Kava_types.shape) Hashtbl.t;
  (* Each variable a `new Map(...)` of no declared type starts, by id. *)
  untyped_maps : (int, unit) Hashtbl.t;
  (* Each variable whose type is written where it is declared, by id. *)
  declared_typed : (int, unit) Hashtbl.t;
  (* B's accepted item loans' and bare items' reads, by offset. *)
  loans : (int, unit) Hashtbl.t;
  bare_items : (int, unit) Hashtbl.t;
  moves : Lexer.source_position appender;
  appends : Ownership_facts.append appender;
  appended : (int * int, unit) Hashtbl.t;
  takes : Ownership_facts.take appender;
  (* The holds and the handovers, each once by its key (a loop's body and
     a closure in it are walked again): a hold by its variable, a handover
     by its variable and its place. *)
  held : Ownership_facts.held appender;
  held_seen : (int, unit) Hashtbl.t;
  handovers : Ownership_facts.handover appender;
  handover_seen : (int * int, unit) Hashtbl.t;
  spent : tracked appender;
  callees : (int, callee) Hashtbl.t;
  matched : (int, unit) Hashtbl.t;
  mutable captured_frames : captured_frame list;
  (* Each binding's scope's base, filled as each scope is entered. *)
  scope_bases : Binding.t option array;
  (* Q8: the program's own top-level declarations, by their names'
     offsets, made once; and the first plain name given an `): own` result,
     in written order, refused once the walk finds nothing else. *)
  made_once : (int, unit) Hashtbl.t;
  mutable plain_bound : (Lexer.source_position * string) option;
  (* Global loans (Steve, 2026-12-17): the program's top-level function
     declarations, by their definitions' offsets; its top-level owned
     variables (`own let`, `own const`), by id; and each such variable a top-level function reads,
     by id, with the first function's name. *)
  top_functions : (int, unit) Hashtbl.t;
  top_variables : (int, unit) Hashtbl.t;
  global_loans : (int, string) Hashtbl.t;
  (* The top-level function whose body the walk is in, and each top-level
     variable handed over or returned in one, newest first: (place, name,
     function, whether returned). *)
  mutable open_top_function : string option;
  mutable handed_in_top_functions : (Lexer.source_position * string * string * bool) list;
}

type walk = { gathered : gathered; function_scope : owner; open_scopes : Int_set.t; result : Ownership_facts.result option }
type flow = { path : path; walk : walk }
type jump_kind = Breaks | Continues
type jump = { kind : jump_kind; label : Ast.label option; path : path }
type out = { falls : path option; jumps : jump list }
type pass = { leaving_paths : path list; back_paths : path list; out : out }

let captured_frame () = { used = appender (); seen = Hashtbl.create 8 }

let started facts ~classes ~binding_count =
  let gathered =
    { facts; classes; loop_items = Hashtbl.create 16; parameters = Hashtbl.create 16; declared_shapes = Hashtbl.create 16; untyped_maps = Hashtbl.create 16; declared_typed = Hashtbl.create 16; loans = Hashtbl.create 16; bare_items = Hashtbl.create 16; moves = appender (); appends = appender (); appended = Hashtbl.create 16; takes = appender ();
      held = appender (); held_seen = Hashtbl.create 16; handovers = appender (); handover_seen = Hashtbl.create 16; spent = appender ();
      callees = Hashtbl.create 16; matched = Hashtbl.create 16; captured_frames = [ captured_frame () ];
      scope_bases = Array.make binding_count None; made_once = Hashtbl.create 16; plain_bound = None;
      top_functions = Hashtbl.create 16; top_variables = Hashtbl.create 16; global_loans = Hashtbl.create 16;
      open_top_function = None; handed_in_top_functions = [] }
  in
  { gathered; function_scope = Top_level; open_scopes = Int_set.empty; result = None }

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

let in_function walk number ~result = { walk with function_scope = In_function number; result = Some result }

let classes walk = walk.gathered.classes
let add_loop_item walk binding iterable = Hashtbl.replace walk.gathered.loop_items (Binding.to_int binding) iterable
let loop_item walk binding = Hashtbl.find_opt walk.gathered.loop_items (Binding.to_int binding)
let add_declared_shape walk binding shape = Hashtbl.replace walk.gathered.declared_shapes (Binding.to_int binding) shape
let declared_shape walk binding = Hashtbl.find_opt walk.gathered.declared_shapes (Binding.to_int binding)
let add_untyped_map walk binding = Hashtbl.replace walk.gathered.untyped_maps (Binding.to_int binding) ()
let is_untyped_map walk binding : bool = Hashtbl.mem walk.gathered.untyped_maps (Binding.to_int binding)
let add_declared_typed walk binding = Hashtbl.replace walk.gathered.declared_typed (Binding.to_int binding) ()
let is_declared_typed walk binding : bool = Hashtbl.mem walk.gathered.declared_typed (Binding.to_int binding)
let add_parameter walk binding = Hashtbl.replace walk.gathered.parameters (Binding.to_int binding) ()
let is_parameter walk binding : bool = Hashtbl.mem walk.gathered.parameters (Binding.to_int binding)
let add_made_once walk (at : Lexer.source_position) = Hashtbl.replace walk.gathered.made_once at.offset ()
let is_made_once walk (at : Lexer.source_position) : bool = Hashtbl.mem walk.gathered.made_once at.offset

let plain_bound_noted walk (at : Lexer.source_position) why =
  match walk.gathered.plain_bound with
  | Some ((first : Lexer.source_position), _) when first.offset <= at.offset -> ()
  | _ -> walk.gathered.plain_bound <- Some (at, why)

let plain_bound walk = walk.gathered.plain_bound

let add_top_function walk (at : Lexer.source_position) = Hashtbl.replace walk.gathered.top_functions at.offset ()
let add_top_variable walk binding = Hashtbl.replace walk.gathered.top_variables (Binding.to_int binding) ()

let global_loan walk (at : Lexer.source_position) ~function_name binding : bool =
  let id = Binding.to_int binding in
  let is_loan : bool = Hashtbl.mem walk.gathered.top_functions at.offset && Hashtbl.mem walk.gathered.top_variables id in
  if is_loan && not (Hashtbl.mem walk.gathered.global_loans id) then Hashtbl.add walk.gathered.global_loans id function_name;
  is_loan

let global_lender walk binding = Hashtbl.find_opt walk.gathered.global_loans (Binding.to_int binding)

let is_top_function walk (at : Lexer.source_position) : bool = Hashtbl.mem walk.gathered.top_functions at.offset
let is_top_variable walk binding : bool = Hashtbl.mem walk.gathered.top_variables (Binding.to_int binding)
let open_top_function walk = walk.gathered.open_top_function
let top_function_opened walk function_name = walk.gathered.open_top_function <- function_name

let handed_in_top_function walk (at : Lexer.source_position) ~name ~function_name ~is_returned =
  walk.gathered.handed_in_top_functions <- (at, name, function_name, is_returned) :: walk.gathered.handed_in_top_functions

let handed_in_top_functions walk = List.rev walk.gathered.handed_in_top_functions

let tracked path binding = found_tracked (Binding.to_int binding) path
let with_tracked path (tracked : tracked) = with_id (Binding.to_int tracked.binding) tracked path

(* KavaOwnershipPaths.status_join, case for case. *)
let status_join one other =
  match (one, other) with
  | Live, Live -> Live
  | Spent line, Spent _ -> Spent line
  | Maybe_spent line, _ -> Maybe_spent line
  | _, Maybe_spent line -> Maybe_spent line
  | Spent line, Live -> Maybe_spent line
  | Live, Spent line -> Maybe_spent line

(* A variable on both ways: the left's record, its status joined; the
   record itself when the status stays. *)
let both_joined (mine : tracked) (theirs : tracked) =
  let status = status_join mine.status theirs.status in
  if status = mine.status then mine else { mine with status }

(* A variable on one way only: spent there is maybe spent. *)
let alone_joined (tracked : tracked) = match tracked.status with Spent line -> { tracked with status = Maybe_spent line } | Live | Maybe_spent _ -> tracked

(* A subtree whose ids only one way holds, each joined alone. *)
let rec alone_tree tree =
  match tree with
  | Empty -> Empty
  | Leaf (id, tracked) -> let joined = alone_joined tracked in if joined == tracked then tree else Leaf (id, joined)
  | Branch { prefix; bit; zero; one } -> branch_rebuilt tree prefix bit (alone_tree zero) (alone_tree one)

(* KavaOwnershipPaths.join_paths: every id of either way, joined. A subtree
   both share physically is its own join (status_join of a status with
   itself is that status), so it is passed at once; the walk goes down only
   where the ways differ, at most a word's bits deep. *)
let rec join (one : path) (other : path) : path =
  if one == other then one
  else
    match (one, other) with
    | Empty, _ -> alone_tree other
    | _, Empty -> alone_tree one
    | Leaf (id, mine), _ -> (
      let rest = alone_tree other in
      match found_tracked id other with Some theirs -> with_id id (both_joined mine theirs) rest | None -> with_id id (alone_joined mine) rest)
    | _, Leaf (id, theirs) -> (
      let rest = alone_tree one in
      match found_tracked id one with Some mine -> with_id id (both_joined mine theirs) rest | None -> with_id id (alone_joined theirs) rest)
    | Branch a, Branch b ->
      if a.bit = b.bit && a.prefix = b.prefix then branch_rebuilt one a.prefix a.bit (join a.zero b.zero) (join a.one b.one)
      else if a.bit < b.bit && has_prefix b.prefix a.prefix a.bit then
        if is_zero_bit b.prefix a.bit then branch_rebuilt one a.prefix a.bit (join a.zero other) (alone_tree a.one)
        else branch_rebuilt one a.prefix a.bit (alone_tree a.zero) (join a.one other)
      else if b.bit < a.bit && has_prefix a.prefix b.prefix b.bit then
        if is_zero_bit a.prefix b.bit then branch_rebuilt other b.prefix b.bit (join one b.zero) (alone_tree b.one)
        else branch_rebuilt other b.prefix b.bit (alone_tree b.zero) (join one b.one)
      else branch_of_two (tree_prefix one) (alone_tree one) (tree_prefix other) (alone_tree other)

let join_all first others = List.fold_left join first others

let join_falls paths = match paths with [] -> None | first :: others -> Some (join_all first others)

(* The same ids with the same statuses; a subtree both share physically
   is the same at once, and the shapes are the ids'. *)
let rec is_same one other : bool =
  one == other
  ||
  match (one, other) with
  | Empty, Empty -> true
  | Leaf (id, mine), Leaf (other_id, theirs) -> id = other_id && mine.status = theirs.status
  | Branch a, Branch b -> a.prefix = b.prefix && a.bit = b.bit && is_same a.zero b.zero && is_same a.one b.one
  | _ -> false

let prune path scope =
  let base = Binding.to_int scope.base in
  let rec drop path id = if id >= base + scope.count then path else drop (without_id id path) (id + 1) in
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

let owned_spends walk =
  List.filter_map
    (fun (spent : tracked) ->
      match (spent.mode, spent.status) with
      | (Owned | Owned_const), (Spent line | Maybe_spent line) -> Some (spent.binding, line)
      | _ -> None)
    (in_order walk.gathered.spent)

let owner_number owner = match owner with Top_level -> None | In_function number -> Some number

let add_held walk (tracked : tracked) =
  let mode : Ownership_facts.held_mode option =
    match tracked.mode with
    | Owned -> Some Owned
    | Owned_const -> Some Owned_const
    | In_out -> Some In_out
    | Lent_parameter -> Some Lent
    | Plain | Part _ -> None
  in
  match mode with
  | None -> ()
  | Some mode ->
    let id = Binding.to_int tracked.binding in
    if not (Hashtbl.mem walk.gathered.held_seen id) then begin
      Hashtbl.add walk.gathered.held_seen id ();
      push walk.gathered.held { binding = tracked.binding; name = tracked.name; mode; owner = owner_number tracked.owner }
    end

let add_handover walk (tracked : tracked) ~(at : Lexer.source_position) (into : Ownership_facts.into) =
  (match tracked.mode with
   | Owned | Owned_const -> ()
   | Plain | In_out | Lent_parameter | Part _ -> invalid_arg "Ownership_paths.add_handover: only an owned variable is handed over");
  let key = (Binding.to_int tracked.binding, at.offset) in
  if not (Hashtbl.mem walk.gathered.handover_seen key) then begin
    Hashtbl.add walk.gathered.handover_seen key ();
    push walk.gathered.handovers { binding = tracked.binding; name = tracked.name; at; into }
  end

let found walk : Ownership_facts.found =
  let takes = in_order walk.gathered.takes in
  { moves = in_order walk.gathered.moves; appends = in_order walk.gathered.appends; takes; held = in_order walk.gathered.held;
    handovers = in_order walk.gathered.handovers;
    loans = List.sort compare (Hashtbl.fold (fun offset () all -> offset :: all) walk.gathered.loans []);
    bare_items = List.sort compare (Hashtbl.fold (fun offset () all -> offset :: all) walk.gathered.bare_items []) }

let add_loan walk offset = Hashtbl.replace walk.gathered.loans offset ()
let add_bare_item walk offset = Hashtbl.replace walk.gathered.bare_items offset ()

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
