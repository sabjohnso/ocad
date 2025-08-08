open Testable
open Ocad

module Euclidean2_tests (S : Scalar.Signature) = struct
  module E2 = struct
    module M = Euclidean2.Make (S)
    include (M : Euclidean.Signature with
    type scalar = S.scalar and
    type vector = M.vector and
    type matrix = M.matrix and
    type cross_type = S.scalar)
  end

  module E2_testing = struct
    let scalar_testable = make_testable E2.pp_scalar E2.equal
    let vector_testable = make_testable E2.pp_vector E2.vector_equal
    let matrix_testable = make_testable E2.pp_matrix E2.matrix_equal
    let vector_list_testable = make_testable
        (fun ppf u -> match u with
           | [x; y ] -> Format.fprintf ppf "[ @[<hov 2> %a;@ %a ] ]" E2.pp_scalar x E2.pp_scalar y
           | _       -> raise (Yikes "This list should have a length of 2"))
        (fun u v -> match u, v with
           | [u1; u2], [v1; v2] -> u1 = v1 && u2 = v2
           | _                  -> raise (Yikes "The lists should both have a length of 2"))

    let matrix_list_testable = make_testable
        (fun ppf u -> match u with
           |  [[xx; xy]; [yx; yy]] ->
             Format.fprintf ppf "[ @[<hov 2> [ @[<hov 2> %a;@ %a ];@ [ @[<hov 2> %a;@ %a ] ] ]"
               E2.pp_scalar xx
               E2.pp_scalar xy
               E2.pp_scalar yx
               E2.pp_scalar yy
           | _       -> raise (Yikes "This should be a list of two two-element lists"))
        (fun a b ->  match a, b with
           |  [[axx; axy]; [ayx; ayy]],  [[bxx; bxy]; [byx; byy]] ->
             axx = bxx &&
             axy = bxy &&
             ayx = byx &&
             ayy = byy
           | _ -> raise (Yikes "Both inputs should be a list of two two-element lists"))


    let gen_scalar () = S.of_float (Float.log (Random.float 1.0))

    let gen_vector () =
      let open E2 in
      vector_of_list [gen_scalar () ; gen_scalar ()]

    let gen_matrix () =
      let open E2 in
      matrix_of_list [[gen_scalar (); gen_scalar ()];
                      [gen_scalar (); gen_scalar ()]]


  end

  let test_scalar_functions () =
    let open E2 in
    let open E2_testing in
    let x = gen_scalar () in
    let y = gen_scalar () in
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
        "pow" (pow (abs x) y)
        (pow (abs x) y);

      Alcotest.(check scalar_testable)
        "div" (x /. y)
        (div x y);

      Alcotest.(check scalar_testable)
        "neg" (zero -. x)
        (neg x);

    end

  let test_vector_functions () =
    let open E2 in
    let open E2_testing in
    let u = gen_vector () in
    let v = gen_vector () in
    let s = gen_scalar () in
    match u, v with
    | {x = x1; y = y1},  {x = x2; y = y2} ->
      begin
        Alcotest.(check scalar_testable)
          "mag" (sqrt (x1 *. x1 +. y1 *. y1))
          (mag u);

        Alcotest.(check vector_testable)
          "v_neg" {x = ~-. x1; y = ~-. y1}
          (v_neg u);

        Alcotest.(check vector_testable)
          "vv_add" {x = x1 +. x2; y = y1 +. y2}
          (vv_add u v);

        Alcotest.(check vector_testable)
          "vv_sub" {x = x1 -. x2; y = y1 -. y2}
          (vv_sub u v);

        Alcotest.(check vector_testable)
          "sv_mul" {x = s *. x1; y = s *. y1}
          (sv_mul s u);

        Alcotest.(check vector_testable)
          "vs_mul" {x = s *. x1; y = s *. y1}
          (vs_mul u s);

        Alcotest.(check scalar_testable)
          "inner product"  ((x1 *. x2) +. (y1 *. y2))
          (dot u v);

        Alcotest.(check scalar_testable)
          "cross product"  ((x1 *. y2) -. (y1 *. x2))
          (cross u v);

        Alcotest.(check matrix_testable)
          "outer product"
          { xx = x1 *. x2; xy = x1 *. y2;
            yx = y1 *. x2; yy = y1 *. y2 }
          (outer u v);

        Alcotest.(check vector_testable)
          "vector_of_list" u
          (vector_of_list [x1; y1]);

        Alcotest.(check vector_list_testable)
          "vector_to_list" [x1; y1]
          (vector_to_list u);

      end

  let test_matrix_functions () =
    let open E2 in
    let open E2_testing in
    let a = gen_matrix () in
    let b = gen_matrix () in
    let u = gen_vector () in
    let s = gen_scalar () in
    match a, b, u with
    | { xx = xx1; xy = xy1;
        yx = yx1; yy = yy1 },
      { xx = xx2; xy = xy2;
        yx = yx2; yy = yy2 },
      { x = ux; y = uy } ->
      begin
        Alcotest.(check matrix_testable)
          "add"
          { xx = xx1 +. xx2; xy = xy1 +. xy2;
            yx = yx1 +. yx2; yy = yy1 +. yy2 }
          (mm_add a b);

        Alcotest.(check matrix_testable)
          "sub"
          { xx = xx1 -. xx2; xy = xy1 -. xy2;
            yx = yx1 -. yx2; yy = yy1 -. yy2 }
          (mm_sub a b);

        Alcotest.(check matrix_testable)
          "mm_mul"
          { xx = xx1 *. xx2 +. xy1 *. yx2; xy = xx1 *. xy2 +. xy1 *. yy2;
            yx = yx1 *. xx2 +. yy1 *. yx2; yy = yx1 *. xy2 +. yy1 *. yy2 }
          (mm_mul a b);

        Alcotest.(check matrix_testable)
          "Hadamard"
          { xx = xx1 *. xx2; xy = xy1 *. xy2;
            yx = yx1 *. yx2; yy = yy1 *. yy2 }
          (had a b);

        Alcotest.(check scalar_testable)
          "det"
          (xx1 *. yy1 -. xy1 *. yx1)
          (det a);

        Alcotest.(check vector_testable)
          "mv_mul"
          { x = xx1 *. ux +. xy1 *. uy; y = yx1 *. ux +. yy1 *. uy}
          (mv_mul a u);

        Alcotest.(check matrix_testable)
          "sm_mul"
          { xx = s *. xx1; xy = s *. xy1;
            yx = s *. yx1; yy = s *. yy1 }
          (sm_mul s a);

        Alcotest.(check matrix_testable)
          "ms_mul"
          { xx = s *. xx1; xy = s *. xy1;
            yx = s *. yx1; yy = s *. yy1 }
          (ms_mul a s);

        Alcotest.(check matrix_list_testable)
          "matrix_to_list" [[xx1; xy1]; [yx1; yy1]]
          (matrix_to_list a);

        Alcotest.(check matrix_testable)
          "matrix_of_list" a
          (matrix_of_list [[xx1; xy1]; [yx1; yy1]]);

      end

  let tests =  [
    ("vector functions", `Quick, test_vector_functions);
    ("scalar functions", `Quick, test_scalar_functions);
    ("matrix functions", `Quick, test_matrix_functions);
  ]
end

module Float_tests = Euclidean2_tests (Scalar_float)
module Rational_tests = Euclidean2_tests (Scalar_rational : Scalar.Signature)

let () =
  Alcotest.run "Euclidean2 Test" [
    ("Euclidean2 with float", Float_tests.tests);
    ("Euclidean2 with rational", Rational_tests.tests)
  ]
