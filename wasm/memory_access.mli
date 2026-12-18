type load_op = I32_load | I64_load | F64_load | I32_load8_u | I64_load32_u

type store_op = I32_store | I64_store | F64_store | I32_store8

type load = private { load_op : load_op; align : int; offset : int }

type store = private { store_op : store_op; align : int; offset : int }

val natural_load_align : load_op -> int
val natural_store_align : store_op -> int

val load : load_op -> align:int -> offset:int -> load
val store : store_op -> align:int -> offset:int -> store
