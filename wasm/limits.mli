type table = private { min_size : int }

type memory = private { min_pages : int }

val largest_pages : int

val table : min_size:int -> table

val memory : min_pages:int -> memory
