module type S = sig
  type t = private int

  val of_int : int -> t
end

module Make (Space : sig val name : string end) () : S = struct
  type t = int

  let of_int value =
    if value < 0 || value > Leb.largest_u32 then
      invalid_arg (Printf.sprintf "%s.of_int: %d is not a u32" Space.name value);
    value
end
