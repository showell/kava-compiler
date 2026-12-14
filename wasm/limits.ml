type table = { min_size : int }

type memory = { min_pages : int }

let largest_pages = 65536

let table ~min_size =
  if min_size < 0 || min_size > Leb.largest_u32 then
    invalid_arg (Printf.sprintf "Limits.table: %d entries is not a u32" min_size);
  { min_size }

let memory ~min_pages =
  if min_pages < 0 || min_pages > largest_pages then
    invalid_arg (Printf.sprintf "Limits.memory: %d pages is outside 0 to %d" min_pages largest_pages);
  { min_pages }
