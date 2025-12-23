let name_value (name : string) : int =
  name
  |> String.to_seq
  |> Seq.map Char.uppercase_ascii
  |> Seq.filter (fun c -> c >= 'A' && c <= 'Z')
  |> Seq.fold_left
       (fun acc c -> acc + (Char.code c - Char.code 'A' + 1))
       0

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
  names
  |> sorted
  |> List.to_seq
  |> Seq.fold_left
       (fun (idx, acc) name -> (idx + 1, acc + (idx * name_value name)))
       (1, 0)
  |> snd
