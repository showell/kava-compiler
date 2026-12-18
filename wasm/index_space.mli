module type S = sig
  type t = private int

  val of_int : int -> t
end

module Make (_ : sig val name : string end) () : S
