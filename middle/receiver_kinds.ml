open Bindings_facts

type receiver_kind = Of_arrays | Of_texts | Unknown

type colour = Unvisited | Open | Known of receiver_kind

type t = { facts : Bindings_facts.t; colours : colour array }

let table (facts : Bindings_facts.t) = { facts; colours = Array.make (binding_count facts.variables) Unvisited }

type frame = { variable : Binding.t; mutable left : assigned list; mutable kind : receiver_kind option }

let variable_kind kinds start =
  match kinds.colours.(Binding.to_int start) with
  | Known kind -> kind
  | Open | Unvisited ->
    let frames = Stack.create () in
    let opened variable =
      let writes = variable_writes kinds.facts.variables variable in
      if variable_origin kinds.facts.variables variable <> Some Local || writes = [] then Some Unknown
      else begin
        kinds.colours.(Binding.to_int variable) <- Open;
        Stack.push { variable; left = writes; kind = None } frames;
        None
      end
    in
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
        kinds.colours.(Binding.to_int frame.variable) <- Known kind;
        ignore (Stack.pop frames);
        if Stack.is_empty frames then answer := kind else given (Stack.top frames) kind
      | _, write :: rest -> (
        frame.left <- rest;
        match write with
        | Given (Array_lit _) -> given frame Of_arrays
        | Given (Text _ | Template _) -> given frame Of_texts
        | Given (Name (_, Local { binding; _ }, _)) -> (
          match kinds.colours.(Binding.to_int binding) with
          | Known kind -> given frame kind
          | Open -> given frame Unknown
          | Unvisited -> ( match opened binding with Some kind -> given frame kind | None -> ()))
        | Given _ | Combined _ | Stepped _ | Destructured _ | Item_of _ -> given frame Unknown)
    done;
    (match kinds.colours.(Binding.to_int start) with Unvisited -> kinds.colours.(Binding.to_int start) <- Known !answer | Open | Known _ -> ());
    !answer

let receiver_kind kinds (receiver : receiver) =
  match receiver with
  | Array_written -> Of_arrays
  | Text_written -> Of_texts
  | Of_variable binding -> variable_kind kinds binding
  | Unread -> Unknown
