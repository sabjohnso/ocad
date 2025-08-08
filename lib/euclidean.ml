(** A module providing a signature for modules implementing
    types and functions relevant to Euclidean spaces *)

module type Signature = sig
  (**  A module type for modules defining types and operators
       relevant to a Euclidean spaces. *)

  include Matrix.Signature

end
