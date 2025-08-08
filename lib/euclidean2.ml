
(* Euclidean.Signature with type scalar = S.scalar *)

module Make (S : Scalar.Signature)  = struct
  (** A module defining a type for Euclidean vectors  in 2-dimensional
      space and functions  operating on *)

  include S

  exception Invalid_list_input_for_vector of scalar list
  exception Invalid_list_input_for_matrix of scalar list list

  type vector = {
    x: scalar;
    y: scalar
  } [@@deriving show]

  let vector_of_list = function
    | [x; y] -> {x = x; y = y}
    | xs     -> raise (Invalid_list_input_for_vector xs)


  (* let vector_pp ppf {x = x; y = y} = Format.fprintf ppf "{ @[<hov 2> x=%a;@ y=%a ] }" pp x pp y *)

  let vector_equal v1 v2 = v1 = v2

  let vector_zero = {x = zero; y = zero}

  let vector_to_list {x = x; y = y} = [x; y]

  type matrix = {
    xx: scalar;
    xy: scalar;
    yx: scalar;
    yy: scalar
  } [@@deriving show]

  (* let matrix_pp ppf {xx = xx; xy = xy; yx = yx; yy = yy} = *)
  (*   Format.fprintf ppf "{@[<hov 2>xx=%a;@ xy=%a;@yx=%a;@yy=%a@]}" *)
  (*     pp xx pp xy pp yx pp yy *)

  let matrix_equal m1 m2 =
    m1 = m2

  let matrix_zero = {xx = zero; xy = zero; yx = zero; yy = zero}

  let matrix_one = {xx = one; xy = zero; yx = zero; yy = one}

  let vv_add {x=x1; y=y1} {x=x2; y=y2} = {
    x = add x1 x2;
    y = add y1 y2;
  }

  let v_neg {x=x; y=y}  = {
    x = neg x;
    y = neg y;
  }

  let vv_sub {x=x1; y=y1} {x=x2; y=y2} = {
    x = sub x1 x2;
    y = sub y1 y2;
  }

  let sv_mul scalar {x=x; y=y}  = {
    x = mul scalar x;
    y = mul scalar y;
  }

  let vs_mul  {x=x; y=y} scalar = {
    x = mul scalar x;
    y = mul scalar y;
  }

  type cross_type = scalar

  let dot {x=x1; y=y1} {x=x2; y=y2} = (add (mul x1 x2) (mul y1 y2))

  let mag v = sqrt (dot v v)

  let cross {x=x1; y=y1} {x=x2; y=y2} = sub (mul x1 y2) (mul y1 x2)

  let trans {xx=xx; xy=xy; yx=yx; yy=yy} = {
    xx = xx; xy = yx;
    yx = xy; yy = yy;
  }

  let trace {xx=xx; xy= _; yx= _; yy=yy} = add xx yy

  let det {xx=xx; xy=xy; yx=yx; yy=yy}  = sub (mul xx yy) (mul xy yx)

  let mm_add {xx=xx1; xy=xy1; yx=yx1; yy=yy1} {xx=xx2; xy=xy2; yx=yx2; yy=yy2} = {
    xx = add xx1 xx2; xy = add xy1 xy2;
    yx = add yx1 yx2; yy = add yy1 yy2
  }

  let mm_sub {xx=xx1; xy=xy1; yx=yx1; yy=yy1} {xx=xx2; xy=xy2; yx=yx2; yy=yy2} = {
    xx = sub xx1 xx2; xy = sub xy1 xy2;
    yx = sub yx1 yx2; yy = sub yy1 yy2
  }

  let sm_mul scalar {xx=xx; xy=xy; yx=yx; yy=yy} = {
    xx = mul scalar xx; xy = mul scalar xy;
    yx = mul scalar yx; yy = mul scalar yy
  }

  let ms_mul {xx=xx; xy=xy; yx=yx; yy=yy} scalar = {
    xx = mul scalar xx; xy = mul scalar xy;
    yx = mul scalar yx; yy = mul scalar yy
  }

  let outer {x=x1; y=y1} {x=x2; y=y2} = {
    xx = mul x1 x2;
    xy = mul x1 y2;
    yx = mul y1 x2;
    yy = mul y1 y2
  }

  let mv_mul {xx=xx; xy=xy; yx=yx; yy=yy} {x=x; y=y} = {
    x = add (mul xx x) (mul xy y);
    y = add (mul yx x) (mul yy y)
  }

  let mm_mul {xx=xx1; xy=xy1; yx=yx1; yy=yy1} {xx=xx2; xy=xy2; yx=yx2; yy=yy2} = {
    xx = add (mul xx1 xx2) (mul xy1 yx2); xy = add (mul xx1 xy2) (mul xy1 yy2);
    yx = add (mul yx1 xx2) (mul yy1 yx2); yy = add (mul yx1 xy2) (mul yy1 yy2)
  }

  let had {xx=xx1; xy=xy1; yx=yx1; yy=yy1} {xx=xx2; xy=xy2; yx=yx2; yy=yy2} = {
    xx = mul xx1 xx2; xy = mul xy1 xy2;
    yx = mul yx1 yx2; yy = mul yy1 yy2
  }

  let matrix_of_list lst = match lst with
    | [[xx; xy]; [yx; yy]] -> { xx = xx; xy = xy;
                                yx = yx; yy = yy }
    | _                    -> raise (Invalid_list_input_for_matrix lst)

  let matrix_to_list {xx=xx; xy=xy; yx=yx; yy=yy} = [[xx; xy]; [yx; yy]]

end
