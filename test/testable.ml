open Alcotest

exception Yikes of string

let make_testable
    (type a)
    (input_pp : Format.formatter -> a -> unit)
    (input_equal : a -> a -> bool) =
  let module M = struct
     type t = a
     let pp = input_pp
     let equal = input_equal
   end in
  (module M: TESTABLE with type t = a)
