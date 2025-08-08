include Float

type scalar = t

let ( ~-.) = neg
let ( +. ) = add
let ( -. ) = sub
let ( *. ) = mul
let ( /. ) = div
let ( ** ) = pow

let recip x = one /. x

let additive_associativity_is_exact = false
let multiplicative_associativity_is_exact = false

let pp_scalar ppf x = Format.fprintf ppf "%s" (to_string x)

let of_float x : float = x
let to_float x : float = x
