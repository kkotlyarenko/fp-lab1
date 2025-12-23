open Fp_lab1_lib

let k = 13
let expect = 23514624000

let digits_list () = Util.digits_of_string Data_euler8.thousand_digits
let digits_array () = digits_list () |> Array.of_list

let test_rec () =
  let ds = digits_list () in
  Alcotest.(check int) "rec" expect (Euler8.max_product_rec k ds)

let test_tail () =
  let arr = digits_array () in
  Alcotest.(check int) "tail" expect (Euler8.max_product_tail k arr)

let test_modular () =
  let ds = digits_list () in
  Alcotest.(check int) "modular" expect (Euler8.max_product_modular k ds)

let test_loops () =
  let arr = digits_array () in
  Alcotest.(check int) "loops" expect (Euler8.max_product_loops k arr)

let test_seq () =
  let ds = digits_list () in
  Alcotest.(check int) "seq" expect (Euler8.max_product_seq k ds)

let () =
  Alcotest.run
    "Euler8"
    [
      ( "implementations",
        [
          Alcotest.test_case "rec" `Quick test_rec;
          Alcotest.test_case "tail" `Quick test_tail;
          Alcotest.test_case "modular" `Quick test_modular;
          Alcotest.test_case "loops" `Quick test_loops;
          Alcotest.test_case "seq" `Quick test_seq;
        ] );
    ]