(* What changes a root while something of it is lent: the freeze A4 and B
   share (docs/ITEM_LOANS.md): ownership_freeze.mli says what each part is. *)

type step = Field of string | Item

(* A path as its root and its steps from it, outermost last reversed:
   [steps] are in order from the root. *)
let path (code : Ast.expression) : (Binding.t * step list) option =
  let rec down (code : Ast.expression) steps =
    match code with
    | Name (_, slot, _) -> Option.map (fun binding -> (binding, steps)) (Ownership_names.variable slot)
    | Member { receiver; key; _ } | Optional_member { receiver; key; _ } -> down receiver (Field key :: steps)
    | Index { receiver; _ } | Optional_index { receiver; _ } -> down receiver (Item :: steps)
    | Chain inner -> down inner steps
    | Call { callee = Member { receiver; key = "entries" | "values" | "keys"; _ }; arguments = []; _ } -> down receiver steps
    | _ -> None
  in
  down code []

(* Whether one list of steps starts the other: a change there reaches what
   the other names, or what holds it. *)
let rec overlaps (a : step list) (b : step list) : bool =
  match (a, b) with
  | [], _ | _, [] -> true
  | Item :: a_rest, Item :: b_rest -> overlaps a_rest b_rest
  | Field x :: a_rest, Field y :: b_rest -> x = y && overlaps a_rest b_rest
  | _ -> false

let reaches (root_binding, frozen_steps) (code : Ast.expression) extra : bool =
  match path code with
  | Some (binding, steps) -> Binding.compare binding root_binding = 0 && overlaps frozen_steps (Long_lists.append steps extra)
  | None -> false

type change = { at : Lexer.source_position; done_at : int; what : string }

let changes ~(frozen : Binding.t * step list) ~(argument_hold : Lexer.source_position -> Kava_types.hold) (statements : Ast.statement list) =
  let found = ref [] in
  let add at done_at what = found := { at; done_at; what } :: !found in
  let stored (target : Ast.target) at (span : Ast.span) what =
    match target with
    | To_member (receiver, key) -> if reaches frozen receiver [ Field key ] then add at span.end_offset what
    | To_index { receiver; _ } -> if reaches frozen receiver [ Item ] then add at span.end_offset what
    | To_name _ -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Assign { target; position; span; _ }) -> stored target position span "this assignment"
      | An_expression (Update { target; position; span; _ }) -> stored target position span "this update"
      | An_expression (Call { callee = Member { receiver; key; position; _ }; span; _ })
      | An_expression (Optional_call { callee = Member { receiver; key; position; _ }; span; _ })
        when Ownership_holds.is_changing_method key && reaches frozen receiver [] ->
        add position span.end_offset ("`" ^ key ^ "`")
      | An_expression (Call { arguments; span; _ }) | An_expression (Optional_call { arguments; span; _ }) ->
        List.iter
          (fun (argument : Ast.element) ->
            match argument with
            | Single (Name (name, slot, at)) when reaches frozen (Name (name, slot, at)) [] -> (
              match argument_hold at with
              | In_out -> add at span.end_offset ("`inout " ^ name ^ "`")
              | Owned -> add at span.end_offset ("`own " ^ name ^ "`")
              | Shared | Lent -> ())
            | _ -> ())
          arguments
      | _ -> ())
    statements;
  List.rev !found

(* The bytes a node spans, where the tree says. *)
let node_bytes (node : Tree_nodes.node) =
  match node with
  | An_expression (Name (name, _, at)) -> Some (at.offset, at.offset + String.length name)
  | An_expression
      ( Binary { span; _ } | Unary { span; _ } | Assign { span; _ } | Update { span; _ } | Call { span; _ } | Index { span; _ }
      | Member { span; _ } | Optional_member { span; _ } | Optional_index { span; _ } | Optional_call { span; _ } ) ->
    Some (span.start_offset, span.end_offset)
  | _ -> None

(* The bytes from the first node of [statements] to the last. *)
let statements_bytes statements =
  let low = ref max_int and high = ref min_int in
  Tree_nodes.iter
    (fun node ->
      match node_bytes node with
      | Some (start, stop) ->
        low := min !low start;
        high := max !high stop
      | None -> ())
    statements;
  if !low <= !high then Some (!low, !high) else None

type live_change = { change : change; item : string; used_at : Lexer.source_position }

let live_change ~(items : Binding.t list) ~changes:(met : change list) (body : Ast.statement) =
  let uses = ref [] and loops = ref [] in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Name (name, slot, at)) -> (
        match Ownership_names.variable slot with
        | Some binding when List.exists (fun item -> Binding.compare item binding = 0) items -> uses := (name, at) :: !uses
        | _ -> ())
      | A_statement ((While _ | For _ | For_of _) as inner) -> ( match statements_bytes [ inner ] with Some bytes -> loops := bytes :: !loops | None -> ())
      | _ -> ())
    [ body ];
  let inside (start, stop) offset : bool = start <= offset && offset < stop in
  let after (change : change) ((_, (at : Lexer.source_position)) : string * Lexer.source_position) : bool =
    at.offset >= change.done_at || List.exists (fun bytes -> inside bytes change.at.offset && inside bytes at.offset) !loops
  in
  List.find_map
    (fun (change : change) ->
      match List.find_opt (after change) (List.rev !uses) with
      | Some (item, used_at) -> Some { change; item; used_at }
      | None -> None)
    met
