module type Signature = sig
  (** This signature includes [Scalar.Signature] and adds to it
      the requirement for a vector type and a number of functions acting
      on [vector]s or [vector]s and [scalar]s *)

  (** {1 Scalars} *)
  include Scalar.Signature

  (** {1 Vectors} *)

  type vector
  (** A type describing a vector *)

  val vector_zero : vector
  (** The additive identity for vectors *)

  val vector_of_list : scalar list -> vector
  (** Construct a vector from a list *)

  val vector_to_list : vector -> scalar list
  (** Construct a list from a vector *)

  (** {2 Operators} *)


  type cross_type
  (** The type of the cross product of Euclidean vectors. The type of
      the cross product should be an alias of the scalar type or the
      vector type depending on the dimensions of the Euclidean space *)

  val mag : vector -> scalar
  (** Return the magnitude of a vector (L2 norm is most common) *)

  val v_neg : vector -> vector
  (** Vector negation (point in oposite direction)  *)

  val vv_add : vector -> vector -> vector
  (** Vector addtion *)


  val vv_sub : vector -> vector -> vector
  (** Vector subtraction *)

  val sv_mul: scalar -> vector -> vector
  (** Vector scalar product with the scalar on the left *)

  val vs_mul: vector -> scalar -> vector
  (** Vector scaling with the scalar on the right *)

  val dot: vector -> vector -> scalar
  (** Inner product of two vectors. The inner product may also be
      known as the dot product or the projection product *)

  (** {2 The Cross Product} *)

  val cross : vector -> vector -> cross_type
  (** Return the cross product of two Eucliean vectors The cross
      product may also be known as the vector product or the the directed
      area product *)

  val pp_vector : Format.formatter -> vector -> unit
  (** Vector pretty printer *)

  val vector_equal : vector -> vector -> bool
  (** Vector equality *)

end
