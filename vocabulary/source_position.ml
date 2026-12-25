type origin = Written | Desugared

type t = { line : int; column : int; offset : int; origin : origin }
