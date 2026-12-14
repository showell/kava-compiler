type t = { align : int; offset : int }

let largest_offset = 0xFFFF_FFFF

let make ~align ~offset =
  if align < 0 then invalid_arg (Printf.sprintf "Memory_argument.make: alignment %d is negative" align);
  if offset < 0 || offset > largest_offset then
    invalid_arg (Printf.sprintf "Memory_argument.make: offset %d is not a u32" offset);
  { align; offset }
