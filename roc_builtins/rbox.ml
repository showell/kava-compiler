type 'a t = Box of 'a [@@unboxed]

let box x = Box x
let unbox (Box x) = x
