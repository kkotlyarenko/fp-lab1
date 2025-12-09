open Util

(* 1) Non-tail recursion *)
let max_product_rec (k:int) (digits:int list) : int =
  let rec prod_rec lst m =
    match lst, m with
    | _, 0 -> 1
    | h::t, m -> h * prod_rec t (m-1)
    | [], _ -> 1
  in
  let rec go xs best =
    match xs with
    | [] -> best
    | _ ->
        let win = prod_rec xs k in
        let best' = if List.length xs >= k then max best win else best in
        go (List.tl xs) best'
  in
  go digits 0

(* 2) Tail recursion with sliding window, reset on zero *)
let max_product_tail (k:int) (digits:int array) : int =
  let n = Array.length digits in
  let rec shrink start i prod =
    if i - start + 1 > k then
      shrink (start + 1) i (prod / digits.(start))
    else
      (start, prod)
  in
  let rec go i start prod best =
    if i = n || k = 0 then best
    else
      let d = digits.(i) in
      if d = 0 then
        go (i + 1) (i + 1) 1 best
      else
        let prod' = prod * d in
        let start', prod'' = shrink start i prod' in
        let best' =
          if i - start' + 1 = k then max best prod'' else best
        in
        go (i + 1) start' prod'' best'
  in
  go 0 0 1 0

(* 3) Modular pipeline: windows -> map(prod) -> fold(max) *)
let max_product_modular (k:int) (digits:int list) : int =
  digits
  |> windows k
  |> List.map prod_list
  |> List.fold_left max 0

(* 4) Imperative loops (C-style) *)
let max_product_loops (k:int) (digits:int array) : int =
  let n = Array.length digits in
  let best = ref 0 in
  for i = 0 to n - k do
    let p = ref 1 and z = ref false in
    for j = 0 to k - 1 do
      if digits.(i+j) = 0 then z := true else p := !p * digits.(i+j)
    done;
    if not !z && !p > !best then best := !p
  done;
  !best

(* 5) Seq variant (lazy) *)
let max_product_seq (k:int) (digits:int list) : int =
  let module S = Seq in
  let arr = Array.of_list digits in
  let n = Array.length arr in
  S.ints 0
  |> S.take (n - k + 1)
  |> S.map (fun i ->
         let p = ref 1 and z = ref false in
         for j = 0 to k - 1 do
           if arr.(i+j) = 0 then z := true else p := !p * arr.(i+j)
         done;
         if !z then 0 else !p)
  |> S.fold_left max 0