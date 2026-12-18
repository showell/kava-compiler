type t

val of_string : Rstr.t -> t
val append : t -> Rstr.t -> t
val contents : t -> Rstr.t
