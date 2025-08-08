include Q

type scalar = Q.t

let ( ~-.) = neg
let ( +. ) = add
let ( -. ) = sub
let ( *. ) = mul
let ( /. ) = div

let pow (base : scalar) (exponent : scalar) =
  of_float (Float.pow (to_float base) (to_float exponent))

let sqrt x =
  of_float (Float.sqrt (to_float x))

let ( ** ) = pow

let recip = inv

let additive_associativity_is_exact = true
let multiplicative_associativity_is_exact = true

let pp_scalar = pp_print
