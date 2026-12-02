module StringMap = Map.Make (String)
open Printf

let file = "input.txt"

let () =
  let read_lines (fname : string) : string list =
    In_channel.with_open_text fname In_channel.input_lines
  in
  let build_freq lst =
    let rec go lst map =
      match (lst, map) with
      | [], map -> map
      | a :: rest, map ->
          go rest
            (StringMap.update a
               (function None -> Some 1 | Some x -> Some (x + 1))
               map)
    in
    go lst StringMap.empty
  in
  let dat = read_lines file in
  let frequency_map = build_freq dat in
  let sorted_lst =
    List.sort
      (fun (_, v1) (_, v2) -> Int.compare v1 v2)
      (StringMap.to_list frequency_map)
    |> List.rev |> List.take 3
  in
  let just_vals = List.map (fun (k, _) -> int_of_string k) sorted_lst in
  let product = List.fold_right (fun x acc -> x * acc) just_vals 1 in
  printf "%d\n " product
