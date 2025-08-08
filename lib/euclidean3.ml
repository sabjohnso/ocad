
(* Euclidean.Signature with type scalar = S.scalar *)

module Make (S : Scalar.Signature)  = struct
  (** A module defining a type for Euclidean vectors  in 2-dimensional
      space and functions  operating on *)

  include S

  exception Invalid_list_input_for_vector of scalar list
  exception Invalid_list_input_for_matrix of scalar list list




  type vector = {
    x: scalar;
    y: scalar;
    z: scalar
  } [@@deriving show]

  let vector_of_list = function
    | [x; y; z] -> {x = x; y = y; z = z}
    | [x; y]    -> {x = x; y = y; z = zero}
    | [x]       -> {x = x; y = zero; z = zero}
    | []        -> {x = zero; y = zero; z = zero}
    | xs     ->
      begin
        Format.printf "%d\n" (List.length xs);
        List.iter (fun x -> Format.printf "%a\n" pp_scalar x) xs;
        raise (Invalid_list_input_for_vector xs);
      end


  let vector_equal v1 v2 = v1 = v2

  let vector_zero = {x = zero; y = zero; z = zero}

  let vector_to_list {x = x; y = y; z = z} = [x; y; z]

  type matrix = {
    xx: scalar; xy: scalar; xz: scalar;
    yx: scalar; yy: scalar; yz: scalar;
    zx: scalar; zy: scalar; zz: scalar
  } [@@deriving show]


  let matrix_equal m1 m2 =
    m1 = m2

  let matrix_zero = {
    xx = zero; xy = zero; xz = zero;
    yx = zero; yy = zero; yz = zero;
    zx = zero; zy = zero; zz = zero;
  }

  let matrix_one = {
    xx =  one; xy = zero; xz = zero;
    yx = zero; yy =  one; yz = zero;
    zx = zero; zy = zero; zz =  one;
  }

  let vv_add {x=x1; y=y1; z=z1} {x=x2; y=y2; z=z2} = {
    x = add x1 x2;
    y = add y1 y2;
    z = add z1 z2;
  }

  let v_neg {x=x; y=y; z=z}  = {
    x = neg x;
    y = neg y;
    z = neg z;
  }

  let vv_sub {x=x1; y=y1; z=z1} {x=x2; y=y2; z=z2} = {
    x = sub x1 x2;
    y = sub y1 y2;
    z = sub z1 z2;
  }

  let sv_mul scalar {x=x; y=y; z=z}  = {
    x = mul scalar x;
    y = mul scalar y;
    z = mul scalar z;
  }

  let vs_mul  {x=x; y=y; z=z} scalar = {
    x = mul scalar x;
    y = mul scalar y;
    z = mul scalar z;
  }

  type cross_type = vector

  let dot {x=x1; y=y1; z=z1} {x=x2; y=y2; z=z2} = add (add (mul x1 x2) (mul y1 y2)) (mul z1 z2)

  let mag v = sqrt (dot v v)

  let cross {x=x1; y=y1; z=z1} {x=x2; y=y2; z=z2} = {
    x = sub (mul y1 z2) (mul z1 y2);
    y = sub (mul z1 x2) (mul x1 z2);
    z = sub (mul x1 y2) (mul y1 x2);
  }

  let trans {xx=xx; xy=xy; xz=xz;
             yx=yx; yy=yy; yz=yz;
             zx=zx; zy=zy; zz=zz} = {
    xx=xx; xy=yx; xz=zx;
    yx=xy; yy=yy; yz=zy;
    zx=xz; zy=yz; zz=zz
  }

  let trace {xx=xx; xy= _; xz= _;
             yx=_ ; yy=yy; yz= _;
             zx= _; zy= _; zz=zz} = add (add xx yy) zz

  let det {xx=xx; xy=xy; xz=xz;
           yx=yx; yy=yy; yz=yz;
           zx=zx; zy=zy; zz=zz} =
    add (sub (mul xx (sub (mul yy zz)  (mul yz zy))) (mul xy (sub (mul yx zz) (mul yz zx))))
      (mul xz (sub (mul yx zy) (mul yy zx)))

  let mm_add
      {xx=xx1; xy=xy1; xz=xz1;
       yx=yx1; yy=yy1; yz=yz1;
       zx=zx1; zy=zy1; zz=zz1}
      {xx=xx2; xy=xy2; xz=xz2;
       yx=yx2; yy=yy2; yz=yz2;
       zx=zx2; zy=zy2; zz=zz2}
    = {
    xx = add xx1 xx2; xy = add xy1 xy2; xz = add xz1 xz2;
    yx = add yx1 yx2; yy = add yy1 yy2; yz = add yz1 yz2;
    zx = add zx1 zx2; zy = add zy1 zy2; zz = add zz1 zz2;
  }

  let mm_sub
      {xx=xx1; xy=xy1; xz=xz1;
       yx=yx1; yy=yy1; yz=yz1;
       zx=zx1; zy=zy1; zz=zz1}
      {xx=xx2; xy=xy2; xz=xz2;
       yx=yx2; yy=yy2; yz=yz2;
       zx=zx2; zy=zy2; zz=zz2} = {
    xx = sub xx1 xx2; xy = sub xy1 xy2; xz = sub xz1 xz2;
    yx = sub yx1 yx2; yy = sub yy1 yy2; yz = sub yz1 yz2;
    zx = sub zx1 zx2; zy = sub zy1 zy2; zz = sub zz1 zz2;
  }

  let sm_mul scalar
    {xx=xx; xy=xy; xz=xz;
     yx=yx; yy=yy; yz=yz;
     zx=zx; zy=zy; zz=zz} = {
    xx = mul scalar xx; xy = mul scalar xy; xz = mul scalar xz;
    yx = mul scalar yx; yy = mul scalar yy; yz = mul scalar yz;
    zx = mul scalar zx; zy = mul scalar zy; zz = mul scalar zz;
  }

  let ms_mul matrix scalar = sm_mul scalar matrix

  let outer {x=x1; y=y1; z=z1} {x=x2; y=y2; z=z2} = {
    xx = mul x1 x2; xy = mul x1 y2; xz = mul x1 z2;
    yx = mul y1 x2; yy = mul y1 y2; yz = mul y1 z2;
    zx = mul z1 x2; zy = mul z1 y2; zz = mul z1 z2;
  }

  let mv_mul
      {xx=xx; xy=xy; xz=xz;
       yx=yx; yy=yy; yz=yz;
       zx=zx; zy=zy; zz=zz}
      {x=x;
       y=y;
       z=z} = {
    x = add (add (mul xx x) (mul xy y)) (mul xz z);
    y = add (add (mul yx x) (mul yy y)) (mul yz z);
    z = add (add (mul zx x) (mul zy y)) (mul zz z);
  }

  let mm_mul {xx=xx1; xy=xy1; xz=xz1;
              yx=yx1; yy=yy1; yz=yz1;
              zx=zx1; zy=zy1; zz=zz1}
      {xx=xx2; xy=xy2; xz=xz2;
       yx=yx2; yy=yy2; yz=yz2;
       zx=zx2; zy=zy2; zz=zz2} = {
    xx = add (add (mul xx1 xx2) (mul xy1 yx2)) (mul xz1 zx2);
    xy = add (add (mul xx1 xy2) (mul xy1 yy2)) (mul xz1 zy2);
    xz = add (add (mul xx1 xz2) (mul xy1 yz2)) (mul xz1 zz2);

    yx = add (add (mul yx1 xx2) (mul yy1 yx2)) (mul yz1 zx2);
    yy = add (add (mul yx1 xy2) (mul yy1 yy2)) (mul yz1 zy2);
    yz = add (add (mul yx1 xz2) (mul yy1 yz2)) (mul yz1 zz2);

    zx = add (add (mul zx1 xx2) (mul zy1 yx2)) (mul zz1 zx2);
    zy = add (add (mul zx1 xy2) (mul zy1 yy2)) (mul zz1 zy2);
    zz = add (add (mul zx1 xz2) (mul zy1 yz2)) (mul zz1 zz2);
  }



let had
      {xx=xx1; xy=xy1; xz=xz1;
       yx=yx1; yy=yy1; yz=yz1;
       zx=zx1; zy=zy1; zz=zz1}
      {xx=xx2; xy=xy2; xz=xz2;
       yx=yx2; yy=yy2; yz=yz2;
       zx=zx2; zy=zy2; zz=zz2}
    = {
    xx = mul xx1 xx2; xy = mul xy1 xy2; xz = mul xz1 xz2;
    yx = mul yx1 yx2; yy = mul yy1 yy2; yz = mul yz1 yz2;
    zx = mul zx1 zx2; zy = mul zy1 zy2; zz = mul zz1 zz2;
  }

  let matrix_of_list lst = match lst with
    | [[xx; xy; xz];
       [yx; yy; yz];
       [zx; zy; zz]] -> {
        xx = xx; xy = xy; xz = xz;
        yx = yx; yy = yy; yz = yz;
        zx = zx; zy = zy; zz = zz
      }
    | _                    -> raise (Invalid_list_input_for_matrix lst)

  let matrix_to_list
      {xx=xx; xy=xy; xz=xz;
       yx=yx; yy=yy; yz=yz;
       zx=zx; zy=zy; zz=zz}
    = [[xx; xy; xz];
       [yx; yy; yz];
       [zx; zy; zz]]




end
