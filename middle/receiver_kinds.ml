(* Each variable's receiver kind, worked out once. Roc oracle:
   KavaBindings.receiver_kind and variable_kind. The Roc re-reads a
   variable's writes at every receiver, with a list of the variables seen;
   here a depth-first walk with three colours keeps each answer. A
   variable met again while its own walk is open is on a cycle, which the
   Roc's `seen` makes Unknown, and so is every variable that reaches it. *)

open Bindings_facts

type receiver_kind = Of_arrays | Of_texts | Unknown

(* A variable's colour: unvisited, its walk open, or its kind kept. *)
type colour = Unvisited | Open | Known of receiver_kind

type t = { facts : Bindings_facts.t; colours : colour array }

let table (facts : Bindings_facts.t) = { facts; colours = Array.make (Array.length facts.origins) Unvisited }

(* An open variable's walk: its writes left to read, and the kind so far
   (None before its first write), or Unknown once one disagrees. *)
type frame = { variable : int; mutable left : assigned list; mutable kind : receiver_kind option }

let variable_kind kinds start =
  match kinds.colours.(start) with
  | Known kind -> kind
  | Open | Unvisited ->
    let frames = Stack.create () in
    (* A new walk, or Unknown at once for a variable that is no local or is
       never written. *)
    let opened variable =
      let writes = kinds.facts.writes.(variable) in
      if kinds.facts.origins.(variable) <> Local || writes = [] then Some Unknown
      else begin
        kinds.colours.(variable) <- Open;
        Stack.push { variable; left = writes; kind = None } frames;
        None
      end
    in
    (* A write's kind given to its frame: one that disagrees, or Unknown,
       makes the frame Unknown, which stops its walk. *)
    let given frame kind =
      match (frame.kind, kind) with
      | _, Unknown -> frame.kind <- Some Unknown
      | Some known, _ when known <> kind -> frame.kind <- Some Unknown
      | _ -> frame.kind <- Some kind
    in
    let answer = ref Unknown in
    (match opened start with Some kind -> answer := kind | None -> ());
    while not (Stack.is_empty frames) do
      let frame = Stack.top frames in
      match (frame.kind, frame.left) with
      | Some Unknown, _ | _, [] ->
        let kind = match frame.kind with Some kind -> kind | None -> Unknown in
        kinds.colours.(frame.variable) <- Known kind;
        ignore (Stack.pop frames);
        if Stack.is_empty frames then answer := kind else given (Stack.top frames) kind
      | _, write :: rest -> (
        frame.left <- rest;
        match write with
        | Given (Array_lit _) -> given frame Of_arrays
        | Given (Text _ | Template _) -> given frame Of_texts
        | Given (Name (_, Local { binding; _ }, _)) -> (
          let other = Binding.to_int binding in
          match kinds.colours.(other) with
          | Known kind -> given frame kind
          | Open -> given frame Unknown
          | Unvisited -> ( match opened other with Some kind -> given frame kind | None -> ()))
        | Given _ | Combined _ | Stepped _ | Destructured _ | Item_of _ -> given frame Unknown)
    done;
    (match kinds.colours.(start) with Unvisited -> kinds.colours.(start) <- Known !answer | Open | Known _ -> ());
    !answer

let receiver_kind kinds (receiver : receiver) =
  match receiver with
  | Array_written -> Of_arrays
  | Text_written -> Of_texts
  | Of_variable binding -> variable_kind kinds (Binding.to_int binding)
  | Unread -> Unknown
