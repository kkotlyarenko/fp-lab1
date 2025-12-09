let () =
  let open Fp_lab1_lib in
  let ds = Util.digits_of_string Data_euler8.thousand_digits in
  let arr = Array.of_list ds in
  let k = 13 in
  Printf.printf "Euler #8 (k=%d)\n" k;
  Printf.printf "  rec:     %d\n" (Euler8.max_product_rec k ds);
  Printf.printf "  tail:    %d\n" (Euler8.max_product_tail k arr);
  Printf.printf "  modular: %d\n" (Euler8.max_product_modular k ds);
  Printf.printf "  loops:   %d\n" (Euler8.max_product_loops k arr);
  Printf.printf "  seq:     %d\n" (Euler8.max_product_seq k ds);
  Printf.printf "\n";

  let names = Data_names.names in
  Printf.printf "Euler #22\n";
  Printf.printf "  rec:     %d\n" (Euler22.total_score_rec names);
  Printf.printf "  tail:    %d\n" (Euler22.total_score_tail names);
  Printf.printf "  modular: %d\n" (Euler22.total_score_modular names);
  Printf.printf "  loops:   %d\n" (Euler22.total_score_loops names);
  Printf.printf "  seq:     %d\n" (Euler22.total_score_seq names);