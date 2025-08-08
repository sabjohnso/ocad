module type Signature = sig
  (** This signature include [Vector.Signature] which in turn includes [Scalar.Signature]
      and adds to those signature a type for matrices and function acting on matrices
      vectors and scalars *)

  include Vector.Signature

  type matrix
  (** A type describing a nxn matrix in a n-dimensional Euclidean space *)

  val matrix_zero : matrix
  (** The additive identity for a matrices *)

  val matrix_one : matrix
  (** The multiplicative identity for matrices *)

  val outer : vector -> vector -> matrix
  (** Return the tensor product of two Euclidean vectors *)

  val trans : matrix -> matrix
  (** Return the transpose or a conjugate transpose for if the scalar
      type is complex *)

  val trace : matrix -> scalar
  (** Return the trace of a matrix *)

  val det : matrix -> scalar
  (** Return the determinant of a matrix *)

  val mm_add : matrix -> matrix -> matrix
  (** Matrix-matrix addition *)

  val mm_sub : matrix -> matrix -> matrix
  (**  Matrix-matrix subtraction *)

  val sm_mul : scalar -> matrix -> matrix
  (** Matrix scaling with the scalar on the left *)

  val ms_mul : matrix -> scalar -> matrix
  (** Matrix scaling with the scalar on the right *)

  val mv_mul : matrix -> vector -> vector
  (** Return the product of a matrix and a vector *)

  val mm_mul : matrix -> matrix -> matrix
  (** Matrix-matrix multiplication *)

  val had : matrix -> matrix -> matrix
  (** Elementwise matrix-matrix multiplication.  The Hadamard product
      is also know as the element-wise product, the entry-wise
      product or the Schur product.

      The Hadamard product has the following properties:
      - commutative (when working with a commutative ring as the scalar which is the case here)
      - associative
      - distributive *)

  val matrix_to_list : matrix -> scalar list list
  (** Convert a matrix to a list of lists *)

  val matrix_of_list : scalar list list -> matrix
  (** Construct a matrix from a list of lists *)

  val pp_matrix : Format.formatter -> matrix -> unit
  (** Matrix pretty printer *)

  val matrix_equal : matrix -> matrix -> bool
  (** Matrix equality *)

end
