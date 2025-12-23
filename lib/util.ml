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

(* Take first k elements of a list *)
let rec take (k : int) : 'a list -> 'a list =
  if k <= 0 then fun _ -> []
  else
    function
    | [] -> []
    | h :: t -> h :: take (k - 1) t

(* Take exactly k elements; returns None if list is too short *)
let rec take_exact (k : int) (xs : 'a list) : 'a list option =
  if k = 0 then Some []
  else
    match xs with
    | [] -> None
    | h :: t ->
        take_exact (k - 1) t
        |> Option.map (fun pref -> h :: pref)

(* Product of list elements *)
let prod_list (xs : int list) : int =
  List.fold_left ( * ) 1 xs

(* Fixed-length windows over a list *)
let windows (k : int) (xs : 'a list) : 'a list list =
  let rec go acc ys =
    match take_exact k ys with
    | None -> List.rev acc
    | Some win ->
        (match ys with
         | [] -> List.rev acc
         | _ :: t -> go (win :: acc) t)
  in
  if k <= 0 then [] else go [] xs

(* Lazy windows over a list *)
let windows_seq (k : int) (xs : 'a list) : 'a list Seq.t =
  let rec next ys () =
    match take_exact k ys with
    | None -> Seq.Nil
    | Some win ->
        (match ys with
         | [] -> Seq.Nil
         | _ :: t -> Seq.Cons (win, next t))
  in
  if k <= 0 then Seq.empty else next xs

(* Array windows version (useful for loops) *)
let windows_array (k:int) (a:int array) : int list list =
  let n = Array.length a in
  let rec build i acc =
    if i + k > n then List.rev acc
    else
      let win =
        let rec take' j acc' =
          if j = k then List.rev acc'
          else take' (j+1) (a.(i+j) :: acc')
        in take' 0 []
      in
      build (i+1) (win :: acc)
  in build 0 []
