open Testable
open Ocad

module Euclidean3_tests (S : Scalar.Signature) = struct

  module E3 = struct
    module M = Euclidean3.Make (S)
    include (M : Euclidean.Signature with
    type scalar = S.scalar and
    type vector = M.vector and
    type matrix = M.matrix and
    type cross_type = M.vector)
  end


  module E3_testing = struct
    let scalar_testable = make_testable E3.pp_scalar E3.equal
    let vector_testable = make_testable E3.pp_vector E3.vector_equal
    let matrix_testable = make_testable E3.pp_matrix E3.matrix_equal
    let vector_list_testable = make_testable
        (fun ppf u -> match u with
           | [x; y; z] -> Format.fprintf ppf "@[<hov 2>[ %a;@ %a;@ %a@] @]"
                            E3.pp_scalar x
                            E3.pp_scalar y
                            E3.pp_scalar z
           | _ -> raise (Yikes "The input list should have three scalars"))

        (fun u v -> match u, v with
           | [ux; uy; uz], [vx; vy; vz] ->
             ux = vx &&
             uy = vy &&
             uz = vz
           | _ -> raise (Yikes "The input lists should both have a length of 3" ))

    let matrix_list_testable = make_testable
        (fun ppf a -> match a with
           | [[axx; axy; axz];
              [ayx; ayy; ayz];
              [azx; azy; azz]] ->
             Format.fprintf ppf "@[<hov 2>[\
                                 @[<hov>[%a;@ %a;@ %a@]@];@ \
                                 @[<hov>[%a;@ %a;@ %a@]@];@ \
                                 @[<hov>[%a;@ %a;@ %a@]@]@] \
                               @]"
                                    E3.pp_scalar axx E3.pp_scalar axy E3.pp_scalar axz
                                    E3.pp_scalar ayx E3.pp_scalar ayy E3.pp_scalar ayz
                                    E3.pp_scalar azx E3.pp_scalar azy E3.pp_scalar azz
           | _ -> raise (Yikes "This should be a list of three three-element lists"))
        (fun a b -> match a, b with
           | [[axx; axy; axz];
              [ayx; ayy; ayz];
              [azx; azy; azz]],
             [[bxx; bxy; bxz];
              [byx; byy; byz];
              [bzx; bzy; bzz]] ->
             axx = bxx && axy = bxy && axz = bxz &&
             ayx = byx && ayy = byy && ayz = byz &&
             azx = bzx && azy = bzy && azz = bzz
           | _ -> raise (Yikes "Both inputs should be a list of three three-element lists"))

    let gen_scalar () = S.of_float (Float.log (Random.float 1.0))

    let gen_vector () =
      let open E3 in
      vector_of_list [gen_scalar () ; gen_scalar ()]

    let gen_matrix () =
      let open E3 in
      matrix_of_list [[gen_scalar (); gen_scalar (); gen_scalar ()];
                      [gen_scalar (); gen_scalar (); gen_scalar ()];
                      [gen_scalar (); gen_scalar (); gen_scalar ()]]

  end

  let test_scalar_functions () =
    let open E3 in
    let open E3_testing in
    let x = gen_scalar() in
    let y = gen_scalar() in
    begin
      Alcotest.(check scalar_testable)
        "add" (x +. y)
        (add x y);

      Alcotest.(check scalar_testable)
        "sub" (x -. y)
        (sub x y);
      Alcotest.(check scalar_testable)
        "mul" (x *. y)
        (mul x y);

      Alcotest.(check scalar_testable)
        "div" (x /. y)
        (div x y);

      Alcotest.(check scalar_testable)
        "neg" (~-. x)
        (neg x);
      ()
    end

  let test_vector_functions () =
    let open E3 in
    let open E3_testing in
    let s = gen_scalar() in
    let u = gen_vector() in
    let v = gen_vector() in
    match u, v with
    | {x = ux; y = uy; z = uz},
      {x = vx; y = vy; z = vz} ->
      begin
        Alcotest.(check scalar_testable)
          "mag" (sqrt (ux *. ux +. uy *. uy +. uz *. uz))
          (mag u);
        Alcotest.(check vector_testable)
          "vv_add" { x = add ux vx;
                  y = add uy vy;
                  z = add uz vz }
          (vv_add u v);

        Alcotest.(check vector_testable)
          "vv_sub" { x = ux -. vx;
                  y = uy -. vy;
                  z = uz -. vz }
          (vv_sub u v);

        Alcotest.(check vector_testable)
          "sv_mul" { x = s *. ux;
                     y = s *. uy;
                     z = s *. uz}
          (sv_mul s u);

        Alcotest.(check vector_testable)
          "vs_mul" { x = s *. ux;
                     y = s *. uy;
                     z = s *. uz}
          (vs_mul u s);

        Alcotest.(check scalar_testable)
          "inner product" (ux *. vx +. uy *. vy +. uz *. vz)
          (dot u v);

        Alcotest.(check matrix_testable)
          "outer product" { xx = ux *. vx; xy = ux *. vy; xz = ux *. vz;
                            yx = uy *. vx; yy = uy *. vy; yz = uy *. vz;
                            zx = uz *. vx; zy = uz *. vy; zz = uz *. vz }
          (outer u v);

        Alcotest.(check vector_list_testable)
          "vector_to_list" [ux; uy; uz]
          [ux; uy; uz];

        Alcotest.(check vector_testable)
          "vector_of_list" u
          (vector_of_list [ux; uy; uz]);

        end

  let test_matrix_functions () =
    let open E3 in
    let open E3_testing in
    let a = gen_matrix () in
    let b = gen_matrix () in
    match a, b with
    | { xx = axx; xy = axy; xz = axz;
        yx = ayx; yy = ayy; yz = ayz;
        zx = azx; zy = azy; zz = azz },
      { xx = bxx; xy = bxy; xz = bxz;
        yx = byx; yy = byy; yz = byz;
        zx = bzx; zy = bzy; zz = bzz } ->
      begin
        Alcotest.(check matrix_testable)
          "add" { xx = add axx bxx; xy = add axy bxy; xz = add axz bxz;
                  yx = add ayx byx; yy = add ayy byy; yz = add ayz byz;
                  zx = add azx bzx; zy = add azy bzy; zz = add azz bzz }
          (mm_add a b);

        Alcotest.(check matrix_testable)
          "sub" { xx = sub axx bxx; xy = sub axy bxy; xz = sub axz bxz;
                  yx = sub ayx byx; yy = sub ayy byy; yz = sub ayz byz;
                  zx = sub azx bzx; zy = sub azy bzy; zz = sub azz bzz }
          (mm_sub a b);

        Alcotest.(check matrix_list_testable)
          "matrix_to_list" [[axx; axy; axz];
                            [ayx; ayy; ayz];
                            [azx; azy; azz]]
          (matrix_to_list a);

        Alcotest.(check matrix_testable)
          "matrix_of_list" a
          (matrix_of_list
             [[axx; axy; axz];
              [ayx; ayy; ayz];
              [azx; azy; azz]]);

        ()
      end

  let tests = [
    ("scalar functions", `Quick, test_scalar_functions);
    ("vector functions", `Quick, test_vector_functions);
    ("matrix functions", `Quick, test_matrix_functions);
  ]
end

module Float_tests = Euclidean3_tests (Scalar_float)
module Rational_tests = Euclidean3_tests (Scalar_rational : Scalar.Signature)

let () =
  Alcotest.run "Euclidean3 Test" [
    ("Euclidean3 with float", Float_tests.tests);
    ("Euclidean3 with rational", Rational_tests.tests)
  ]
