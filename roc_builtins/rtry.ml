let map_err (t : ('a, 'e) result) (f : 'e -> 'f) : ('a, 'f) result = match t with Ok v -> Ok v | Error e -> Error (f e)

let is_ok (t : ('a, 'e) result) = match t with Ok _ -> true | Error _ -> false
