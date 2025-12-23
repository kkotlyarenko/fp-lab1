open Fp_lab1_lib

let expect = 871198282
let names () = Data_names.names

let test_rec () =
  Alcotest.(check int) "rec" expect (Euler22.total_score_rec (names ()))

let test_tail () =
  Alcotest.(check int) "tail" expect (Euler22.total_score_tail (names ()))

let test_modular () =
  Alcotest.(check int) "modular" expect (Euler22.total_score_modular (names ()))

let test_loops () =
  Alcotest.(check int) "loops" expect (Euler22.total_score_loops (names ()))

let test_seq () =
  Alcotest.(check int) "seq" expect (Euler22.total_score_seq (names ()))

let () =
  Alcotest.run
    "Euler22"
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
