type load_op = I32_load | I64_load | F64_load | I32_load8_u | I64_load32_u

type store_op = I32_store | I64_store | F64_store | I32_store8

type load = { load_op : load_op; align : int; offset : int }

type store = { store_op : store_op; align : int; offset : int }

let natural_load_align (op : load_op) =
  match op with
  | I32_load -> 2
  | I64_load | F64_load -> 3
  | I32_load8_u -> 0
  | I64_load32_u -> 2

let natural_store_align (op : store_op) =
  match op with
  | I32_store -> 2
  | I64_store | F64_store -> 3
  | I32_store8 -> 0

let check_immediate what ~natural ~align ~offset =
  if align < 0 || align > natural then
    invalid_arg (Printf.sprintf "Memory_access.%s: alignment %d is outside 0 to the natural %d" what align natural);
  if offset < 0 || offset > Leb.largest_u32 then
    invalid_arg (Printf.sprintf "Memory_access.%s: offset %d is not a u32" what offset)

let load load_op ~align ~offset : load =
  check_immediate "load" ~natural:(natural_load_align load_op) ~align ~offset;
  { load_op; align; offset }

let store store_op ~align ~offset : store =
  check_immediate "store" ~natural:(natural_store_align store_op) ~align ~offset;
  { store_op; align; offset }
