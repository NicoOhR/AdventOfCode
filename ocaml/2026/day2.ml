#use "topfind"

#require "batteries"

open Batteries
open Printf

let file = "input.txt"

let read_line (fname : string) : char list =
  In_channel.with_open_text fname In_channel.input_all
  |> String.trim |> String.to_list

(*part 1*)
let encoding (c : char) : int =
  match c with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "invalid station color"

let modish_six (x : int) : int = if x mod 6 > 0 then x mod 6 else 6 + (x mod 6)

let dist lst =
  let rec go acc = function
    | a :: b :: rest -> go (modish_six (b - a) :: acc) (b :: rest)
    | _ -> List.rev acc
  in
  go [] lst

(*part 2, rearrange to get the maximal distance. 
This is just the list sorted in reverse order with
the r block coming in the front*)
let rearrange (lst : int list) : int list =
  let split (lst : int list) =
    let rec go acc = function
      | 0 :: rest -> (acc, 0 :: rest)
      | a :: rest -> go (a :: acc) rest
      | _ -> failwith "malformed input"
    in
    go [] lst
  in
  let rest, zeros = split lst in
  zeros @ List.rev rest

let () =
  let chars = 'r' :: read_line file in
  let encodings = List.map encoding chars in
  let dists = dist encodings in

  let part_two_ordering = List.sort compare encodings |> List.rev in
  let part_two_arrangement = rearrange part_two_ordering in
  let part_two_dists = dist part_two_arrangement in
  let part_two_total = List.fold ( + ) 0 part_two_dists in

  printf "Input ";
  (List.iter @@ printf "%c") chars;
  printf "\n";
  printf "Encodings ";
  (List.iter @@ printf "%d") encodings;
  printf "\n";
  printf "Dists ";
  (List.iter @@ printf "%d") dists;
  printf "\n Part 1:";
  printf "%d" (List.fold ( + ) 0 dists);
  printf "\n Ordered: ";
  (List.iter @@ printf "%d") part_two_ordering;
  printf "\n";
  printf "Rearranged: ";
  (List.iter @@ printf "%d") part_two_arrangement;
  printf "\n";
  printf "Part 2: ";
  (List.iter @@ printf "%d") part_two_dists;
  printf "\n%d" part_two_total
