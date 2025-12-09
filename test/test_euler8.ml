open Fp_lab1_lib

let () =
  let ds = Util.digits_of_string Data_euler8.thousand_digits in
  let arr = Array.of_list ds in
  let k = 13 in
  let expect = 23514624000 in
  assert (Euler8.max_product_modular k ds = expect);
  assert (Euler8.max_product_loops k arr = expect);
  assert (Euler8.max_product_seq k ds = expect);
  assert (Euler8.max_product_tail k arr = expect);
  print_endline "Euler #8: OK";