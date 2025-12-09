(* Parse a string into a list of digits *)
let digits_of_string (s : string) : int list =
  let n = String.length s in
  let rec loop acc i =
    if i = n then List.rev acc
    else
      match s.[i] with
      | '0' .. '9' as c -> loop (int_of_char c - int_of_char '0' :: acc) (i+1)
      | _ -> loop acc (i+1)
  in
  loop [] 0

(* Product of list elements *)
let prod_list (xs : int list) : int =
  List.fold_left ( * ) 1 xs

(* Fixed-length windows over a list *)
let windows (k : int) (xs : 'a list) : 'a list list =
  let rec take k xs =
    if k = 0 then [] else
    match xs with
    | [] -> []
    | h::t -> h :: take (k-1) t
  in
  let rec drop k xs =
    if k = 0 then xs else
    match xs with
    | [] -> []
    | _::t -> drop (k-1) t
  in
  let rec go acc ys =
    match ys with
    | [] -> List.rev acc
    | _ ->
        let win = take k ys in
        if List.length win < k then List.rev acc
        else go (win :: acc) (drop 1 ys)
  in
  go [] xs

(* Array windows version (useful for loops) *)
let windows_array (k:int) (a:int array) : int list list =
  let n = Array.length a in
  let rec build i acc =
    if i + k > n then List.rev acc
    else
      let win =
        let rec take j acc' =
          if j = k then List.rev acc'
          else take (j+1) (a.(i+j) :: acc')
        in take 0 []
      in
      build (i+1) (win :: acc)
  in build 0 []