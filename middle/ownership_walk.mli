(* The walk of the ownership rules over the program's tree: each statement,
   pattern, function and expression in turn, with the state of every
   variable it can reach. Its functions call each other, so they stay in
   one module. Roc oracle: KavaOwnershipWalk (kava/roc/KavaOwnershipWalk.roc).
   A refusal is raised as Ownership_names.Refused. *)

(* A block walked from a flow: where it leaves. *)
val block : Ast.block -> Ownership_paths.flow -> Ownership_paths.out
