let name_value (name : string) : int =
  let total = ref 0 in
  for i = 0 to String.length name - 1 do
    let c = Char.uppercase_ascii name.[i] in
    if c >= 'A' && c <= 'Z' then total := !total + (Char.code c - Char.code 'A' + 1)
  done;
  !total

let sorted names = List.sort String.compare names

(* 1) Non-tail recursion *)
let total_score_rec (names : string list) : int =
  let rec score idx lst =
    match lst with
    | [] -> 0
    | h :: t -> (idx * name_value h) + score (idx + 1) t
  in
  score 1 (sorted names)

(* 2) Tail recursion *)
let total_score_tail (names : string list) : int =
  let rec score idx acc lst =
    match lst with
    | [] -> acc
    | h :: t ->
        let acc' = acc + (idx * name_value h) in
        score (idx + 1) acc' t
  in
  score 1 0 (sorted names)

(* 3) Modular map/fold *)
let total_score_modular (names : string list) : int =
  names
  |> sorted
  |> List.mapi (fun i name -> (i + 1) * name_value name)
  |> List.fold_left ( + ) 0

(* 4) Imperative loops *)
let total_score_loops (names : string list) : int =
  let arr = sorted names |> Array.of_list in
  let n = Array.length arr in
  let total = ref 0 in
  for i = 0 to n - 1 do
    total := !total + ((i + 1) * name_value arr.(i))
  done;
  !total

(* 5) Seq (lazy) *)
let total_score_seq (names : string list) : int =
  let module S = Seq in
  let arr = Array.of_list (sorted names) in
  let n = Array.length arr in
  S.ints 0
  |> S.take n
  |> S.map (fun i -> (i + 1) * name_value arr.(i))
  |> S.fold_left ( + ) 0
