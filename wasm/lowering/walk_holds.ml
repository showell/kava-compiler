open Ast

type lowering = {
  code : Code.t;
  flag_local : unit -> int;
  owner_value : Binding.t -> int;
  release : Binding.t -> (unit -> unit) option;
}

type event =
  | Loop_met of expression
  | Loop_entered of { iterable_value : int; depth : int }
  | Loop_left
  | Owner_given of { owner : Binding.t; old : int; release : unit -> unit; is_given_back : bool }
  | Jumped of { depth : int }
  | Copy_entered
  | Copy_left

type start = { owner : Binding.t; flag : int; owner_value : int option }
type walk = { walked : Binding.t; value : int; depth : int; flag : int }

type t = {
  mutable walks : walk list;
  mutable met : start list list;
  mutable entered : walk list list;
  mutable hidden : walk list list;
}

let create () = { walks = []; met = []; entered = []; hidden = [] }

let add (l : lowering) instruction = Code.add l.code instruction
let local_get l n = add l (Wasm_instr.Local_get (Local_index.of_int n))
let local_set l n = add l (Wasm_instr.Local_set (Local_index.of_int n))
let i32_const l n = add l (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))
let numeric l op = add l (Wasm_instr.Numeric op)

let under (l : lowering) body =
  let label = Code.if_ l.code Block_type.Empty in
  body ();
  Code.end_ l.code label

let is_owner_walked binding (w : walk) : bool = Binding.compare w.walked binding = 0

let met t l (iterable : expression) =
  let starts =
    List.filter_map
      (fun binding ->
        if l.release binding = None then None
        else begin
          let flag = l.flag_local () in
          i32_const l 0;
          local_set l flag;
          let owner_value =
            match iterable with
            | Name (_, Local { binding = named; _ }, _) when Binding.compare named binding = 0 -> None
            | _ -> Some (l.owner_value binding)
          in
          Some { owner = binding; flag; owner_value }
        end)
      (Ownership_freeze.roots iterable)
  in
  t.met <- starts :: t.met

let entered t ~iterable_value ~depth =
  match t.met with
  | [] -> invalid_arg "Walk_holds: a loop entered that was never met"
  | starts :: rest ->
      t.met <- rest;
      let opened =
        Long_lists.map
          (fun { owner; flag; owner_value } ->
            let w = { walked = owner; value = Option.value owner_value ~default:iterable_value; depth; flag } in
            t.walks <- w :: t.walks;
            w)
          starts
      in
      t.entered <- opened :: t.entered

let held_released t l (w : walk) =
  match l.release w.walked with
  | Some release ->
      let outer = List.filter (fun (o : walk) -> o != w && is_owner_walked w.walked o && o.depth < w.depth) t.walks in
      local_get l w.flag;
      List.iter (fun (o : walk) -> local_get l w.value; local_get l o.value; numeric l Numeric_op.I64_ne; numeric l Numeric_op.I32_and) outer;
      under l (fun () ->
          local_get l w.value;
          release ())
  | None -> ()

let left t l =
  match t.entered with
  | [] -> invalid_arg "Walk_holds: a loop left that was never entered"
  | walks :: rest ->
      t.entered <- rest;
      List.iter
        (fun (w : walk) ->
          t.walks <- List.filter (fun (o : walk) -> o != w) t.walks;
          held_released t l w)
        walks

let given t l ~owner ~old ~release ~is_given_back =
  let walks = List.filter (is_owner_walked owner) t.walks in
  if is_given_back && walks <> [] then invalid_arg "Walk_holds: a give-back inside a walk of its owner, whose held release would take the deep plan (q239)";
  List.iter
    (fun (w : walk) ->
      local_get l old; local_get l w.value; numeric l Numeric_op.I64_eq;
      under l (fun () -> i32_const l 1; local_set l w.flag))
    walks;
  i32_const l 1;
  List.iter (fun (w : walk) -> local_get l old; local_get l w.value; numeric l Numeric_op.I64_ne; numeric l Numeric_op.I32_and) walks;
  under l (fun () ->
      local_get l old;
      release ())

let event t l = function
  | Loop_met iterable -> met t l iterable
  | Loop_entered { iterable_value; depth } -> entered t ~iterable_value ~depth
  | Loop_left -> left t l
  | Owner_given { owner; old; release; is_given_back } -> given t l ~owner ~old ~release ~is_given_back
  | Jumped { depth } -> List.iter (fun (w : walk) -> if w.depth > depth then held_released t l w) t.walks
  | Copy_entered ->
      t.hidden <- t.walks :: t.hidden;
      t.walks <- []
  | Copy_left -> (
      match t.hidden with
      | [] -> invalid_arg "Walk_holds: an inlined copy left that was never entered"
      | walks :: rest ->
          t.hidden <- rest;
          t.walks <- walks)
