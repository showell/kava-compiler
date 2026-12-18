type lowering = {
  code : Code.t;
  flag_local : unit -> int;
  owner_value : Binding.t -> int;
  release : Binding.t -> (unit -> unit) option;
}

type event =
  | Loop_met of Ast.expression
  | Loop_entered of { iterable_value : int; depth : int }
  | Loop_left
  | Owner_given of { owner : Binding.t; old : int; release : unit -> unit; is_given_back : bool }
  | Jumped of { depth : int }
  | Copy_entered
  | Copy_left

type t

val create : unit -> t

val event : t -> lowering -> event -> unit
