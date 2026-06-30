type options = { file : string option; top_n : int }

let default_options = { file = None; top_n = 5 }

let usage () =
  prerr_endline "Usage: ocaml token_trail.ml [--top N] [FILE]";
  prerr_endline "Reads FILE or stdin, then prints likely next tokens."

let parse_args argv =
  let rec loop opts i =
    if i >= Array.length argv then opts
    else
      match argv.(i) with
      | "--top" when i + 1 < Array.length argv -> (
          let top_n =
            try max 1 (int_of_string argv.(i + 1))
            with Failure _ ->
              usage ();
              exit 2
          in
          loop { opts with top_n } (i + 2))
      | "--help" | "-h" ->
          usage ();
          exit 0
      | file when opts.file = None -> loop { opts with file = Some file } (i + 1)
      | _ ->
          usage ();
          exit 2
  in
  loop default_options 1

let read_all channel =
  let buffer = Buffer.create 1024 in
  (try while true do
     Buffer.add_string buffer (input_line channel);
     Buffer.add_char buffer '\n'
   done with End_of_file -> ());
  Buffer.contents buffer

let is_word_char = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '\'' | '-' -> true | _ -> false

let push_token acc token =
  if Buffer.length token = 0 then acc
  else
    let word = String.lowercase_ascii (Buffer.contents token) in
    Buffer.clear token;
    word :: acc

let tokenize text =
  let token = Buffer.create 16 in
  let tokens = ref [] in
  String.iter (fun ch ->
    if is_word_char ch then Buffer.add_char token ch
    else if ch = '.' || ch = '!' || ch = '?' then (
      tokens := push_token !tokens token;
      tokens := "." :: !tokens)
    else tokens := push_token !tokens token) text;
  List.rev (push_token !tokens token)

let add_transition table current next =
  let counts =
    match Hashtbl.find_opt table current with
    | Some counts -> counts
    | None ->
        let counts = Hashtbl.create 8 in
        Hashtbl.add table current counts;
        counts
  in
  let count = match Hashtbl.find_opt counts next with Some n -> n | None -> 0 in
  Hashtbl.replace counts next (count + 1)

let transitions tokens =
  let table = Hashtbl.create 64 in
  let rec loop = function
    | current :: next :: rest -> add_transition table current next; loop (next :: rest)
    | _ -> table in
  loop tokens;
  table

let compare_count (left_token, left_count) (right_token, right_count) =
  let by_count = compare right_count left_count in
  if by_count <> 0 then by_count else compare left_token right_token

let sorted_counts counts = Hashtbl.fold (fun token count acc -> (token, count) :: acc) counts [] |> List.sort compare_count

let take n items =
  let rec loop remaining acc = function
    | _ when remaining = 0 -> List.rev acc
    | [] -> List.rev acc
    | item :: rest -> loop (remaining - 1) (item :: acc) rest
  in
  loop n [] items

let render_choices top_n counts =
  counts |> take top_n
  |> List.map (fun (next, count) -> Printf.sprintf "%s(%d)" next count)
  |> String.concat ", "

let print_table top_n table =
  Hashtbl.fold (fun token counts acc -> (token, sorted_counts counts) :: acc) table []
  |> List.sort (fun (left, _) (right, _) -> compare left right)
  |> List.iter (fun (token, counts) ->
       Printf.printf "%-16s -> %s\n" token (render_choices top_n counts))

let read_input = function
  | None -> read_all stdin
  | Some path ->
      let channel = open_in path in
      Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () -> read_all channel)

let () =
  let opts = parse_args Sys.argv in
  let tokens = tokenize (read_input opts.file) in
  match tokens with
  | [] | [ _ ] -> prerr_endline "Need at least two tokens to build a trail."
  | _ -> tokens |> transitions |> print_table opts.top_n
