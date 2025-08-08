module type Signature = sig
  type scalar
  (** A type whose behavior approximates that of a field *)

  val zero : scalar
  (** Additivive identity element *)

  val one : scalar
  (** Multiplicative identity element *)

  val add : scalar -> scalar -> scalar
  (** Scalar addition. *)

  val ( +. ) : scalar -> scalar -> scalar
  (** Infix scalar addition *)

  val sub : scalar -> scalar -> scalar
  (** Scalar subtraction *)

  val ( -. ) : scalar -> scalar -> scalar
  (** Infix scalar subtraction *)

  val mul : scalar -> scalar -> scalar
  (** Scalar multiplication. *)

  val ( *. )  : scalar -> scalar -> scalar
  (** Infix scalar multiplication *)

  val div : scalar -> scalar -> scalar
  (** Scalar division. *)

  val ( /. ) : scalar -> scalar -> scalar
  (** Infix scalar division *)

  val neg : scalar -> scalar
  (** Unary negation (additive inversion) *)

  val ( ~-. ) : scalar -> scalar
  (** Prefix negation *)

  val recip : scalar -> scalar
  (** Unary reciprocal (multiplicative inversion)  *)

  val pow : scalar -> scalar -> scalar
  (** Exponentiation. *)

  val ( ** ) : scalar -> scalar -> scalar
  (** Infix exponentiation *)

  val sqrt : scalar -> scalar
  (** Square root. *)

  val abs : scalar -> scalar
  (** Absolute value *)

  val additive_associativity_is_exact : bool
  (** A flag indicating whether associativity of addition holds
      ([true]) or does not hold ([false]) but is approximate, like it
      is for floating-point numbers. It must be at least be
      approximate. *)

  val multiplicative_associativity_is_exact : bool
  (** A flag indicating whether associativity of multiplication holds
      ([true]) or does not hold ([false]) but is approximate, like it
      is for floating-point numbers. It must be at least be
      approximate.*)

  val of_float : float -> scalar
  (** Construct a scalar from a float *)

  val to_float : scalar -> float
  (** Convert a scalar to a float *)

  val of_string : string -> scalar
  (** Convert the given string to a scalar or raise an error if the
      content of the string does not conform to the requirements
      to parse it. *)

  (* val of_string_opt : string -> scalar option *)
  (** Same as of_string, but returns None instead of raising. *)

  val to_string : scalar -> string
  (** Return the string representation of a scalar
      number. Implementations should ensure that the string returned
      by [to_string] always satisfies the requirements of
      [of_string]. *)

  val pp_scalar : Format.formatter -> scalar -> unit
  (** Pretty printer *)

  val equal : scalar -> scalar -> bool
  (** Equality *)

end
