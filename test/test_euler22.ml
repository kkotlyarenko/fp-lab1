open Fp_lab1_lib

let () =
  let names = Data_names.names in
  let expect = 871198282 in
  assert (Euler22.total_score_rec names = expect);
  assert (Euler22.total_score_tail names = expect);
  assert (Euler22.total_score_modular names = expect);
  assert (Euler22.total_score_loops names = expect);
  assert (Euler22.total_score_seq names = expect);
  print_endline "Euler #22: OK";
