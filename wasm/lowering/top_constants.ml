(* A program's top-level constants read as their literals: the one home of
   that rule. A top-level `const` whose initializer is a number literal,
   declared before the program's first statement that can run code, holds
   that number wherever it is read: nothing runs before it is set (the
   statements before it are function declarations, which run nothing, and
   declarations whose initializers are literals), and a `const` is never
   written again (kava refuses it). So a function reads it as the literal,
   not as its global, and a later fact (Small_products) reads its value.

   The old js-to-wasm compiler read such constants the same way
   (roc-js-interpreter's wasm/roc/LowerContext.roc, top_constants_of, whose
   read_as is Literal for a constant set by a literal). Its rule took any
   one-write top-level slot set by a literal; this one stops at the first
   statement that can run code, so no function can be called before the
   constant is set, and a read of the literal is a read of the global's
   value at every moment a read can happen. *)

open Ast

(* Whether a declarator's initializer runs no code: none, or a literal. *)
let runs_no_code (d : declarator) =
  match d.init with None | Some (Number _ | Text _ | Boolean _) -> true | Some _ -> false

(* A `const` declarator's binding and its number literal, when it is one. *)
let number_constant (d : declarator) =
  match d.pattern, d.init with
  | Leaf (To_name (_, Local { binding; _ }, _)), Some (Number _ as literal) -> Some (binding, literal)
  | _ -> None

(* The program's top-level constants read as their literals: each binding
   with its number literal, from the program's statements in order, up to
   the first that can run code. *)
let of_statements (statements : statement list) : (Binding.t * expression) list =
  let rec walk found = function
    | (Function_declaration _ | Empty) :: rest -> walk found rest
    | Declare (kind, declarators) :: rest when List.for_all runs_no_code declarators ->
        let named = if kind = Const then List.filter_map number_constant declarators else [] in
        walk (List.rev_append named found) rest
    | _ -> List.rev found
  in
  walk [] statements
