open Ast

type access = Read of expression | Store of write

let same_access (a : access) (b : access) : bool = match a, b with Read x, Read y -> x == y | Store x, Store y -> x == y | _ -> false

module Access_table = Hashtbl.Make (struct
  type t = access
  let equal = same_access
  let hash (a : access) = match a with Read e -> Hashtbl.hash (Ast_places.expression_place e) | Store w -> Hashtbl.hash (Ast_places.write_place w)
end)

type t = { index : Binding.t; limit : expression; arrays : Binding.t list; accesses : (access * Binding.t) list }

let same = Stepped_loops.same

let named = Stepped_loops.named

let is_index i e : bool = Stepped_loops.is_index i e

let is_whole_array ~lays_out facts binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Array item) -> lays_out item | _ -> false

let is_integer facts binding : bool = Program_facts.binding_kind facts binding = Some Value_kind.Integer

exception Kept

let of_loop ~(lays_out : Kava_types.shape -> bool) (facts : Program_facts.t) (s : statement) : t option =
  match Stepped_loops.of_loop s with
  | Some { index = i; bound = Below; direction = Up; limit; walked; _ } -> (
      let written = Program_facts.Binding_table.create 8 in
      let accesses = ref [] in
      let wrote b = if not (same b i) then Program_facts.Binding_table.replace written b () in
      try
        Local_writes.iter
          ~each:(function
            | Tree_nodes.A_statement (While _ | For _ | For_of _) -> raise Kept
            | Tree_nodes.An_expression (Call _ | Optional_call _ | New _ | Function _) | Tree_nodes.A_write (Destructure _) -> raise Kept
            | Tree_nodes.A_write (Assign { target = To_index { receiver; key; _ }; operator = Set; _ } as store) when is_index i key -> (
                match named receiver with Some a -> accesses := (Store store, a, true) :: !accesses | None -> raise Kept)
            | Tree_nodes.A_write (Assign { target = To_index _; _ } | Update { target = To_index _; _ }) -> raise Kept
            | Tree_nodes.An_expression (Index { receiver; key; _ } as read) when is_index i key -> (
                match named receiver with Some a -> accesses := (Read read, a, false) :: !accesses | None -> ())
            | _ -> ())
          (fun b _ -> wrote b)
          walked;
        let steady b = not (Program_facts.Binding_table.mem written b) && not (same b i) in
        let limit_steady =
          match limit with
          | Number (f, _, _) -> Float.is_integer f
          | Name (_, Local { binding; _ }, _) -> steady binding && is_integer facts binding
          | Member { receiver; key = "length"; _ } -> (
              match named receiver with Some x -> steady x && is_whole_array ~lays_out facts x | None -> false)
          | _ -> false
        in
        let inside a = steady a && is_whole_array ~lays_out facts a in
        if List.exists (fun (_, a, is_store) -> is_store && not (inside a)) !accesses then raise Kept;
        let proved = List.filter_map (fun (access, a, _) -> if inside a then Some (access, a) else None) !accesses in
        if not limit_steady || not (is_integer facts i) || proved = [] then None
        else
          let met = Program_facts.Binding_table.create 8 in
          let arrays =
            List.filter_map
              (fun (_, a) -> if Program_facts.Binding_table.mem met a then None else (Program_facts.Binding_table.replace met a (); Some a))
              (List.rev proved)
          in
          Some { index = i; limit; arrays; accesses = List.rev proved }
      with Kept -> None)
  | Some _ | None -> None
