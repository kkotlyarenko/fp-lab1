let read_file path =
  let ic = open_in path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let rec find_in_parents dir filename =
  let candidate = Filename.concat dir filename in
  if Sys.file_exists candidate then Some candidate
  else
    let parent = Filename.dirname dir in
    if parent = dir then None else find_in_parents parent filename

let locate_names_file () =
  match Sys.getenv_opt "NAMES_TXT_PATH" with
  | Some path when Sys.file_exists path -> path
  | _ ->
      let cwd = Sys.getcwd () in
      (match find_in_parents cwd "names.txt" with
       | Some path -> path
       | None -> invalid_arg "names.txt file not found")

let raw_names = read_file (locate_names_file ())

let names : string list =
  raw_names
  |> String.split_on_char ','
  |> List.filter_map (fun token ->
         let token = String.trim token in
         if token = "" then None
         else
           let len = String.length token in
           if len >= 2 && token.[0] = '"' && token.[len - 1] = '"'
           then Some (String.sub token 1 (len - 2))
           else Some token)
