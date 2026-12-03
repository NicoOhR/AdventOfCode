#use "topfind"

#require "batteries"

module PairSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

open Batteries
open Printf

(*
1. First you find a # in a row, noting index_tr and row

2. Go until you find another #, noting index_tl

3. Check that grid[row + (index_tl - index_tr)][index_tr] and grid[row + (index_tl - index_tr)][index_tr] are = '#', if yes increment 

4. Return to 2

It might be easier to just generate all pairs of indecies, and check for set membership, yeah that's just easier
*)

(*This is, I think, strictly worse than filter + combinations runtime complexity wise, it's also less readable I think*)
let find_tree_pairs_in_row row =
  let rec inner_go acc l_idx r_idx = function
    | '#' :: rest -> inner_go ((l_idx, r_idx) :: acc) l_idx (r_idx + 1) rest
    | '.' :: rest -> inner_go acc l_idx (r_idx + 1) rest
    | [] -> acc
    | _ -> failwith "malformed list"
  in
  let rec top_go acc curr_idx = function
    | '#' :: rest ->
        top_go (inner_go acc curr_idx (curr_idx + 1) rest) (curr_idx + 1) rest
    | '.' :: rest -> top_go acc (curr_idx + 1) rest
    | [] -> acc
    | _ -> failwith "malformed list"
  in
  top_go [] 0 row

let find_square sets idx (lx, rx) =
  match sets.(idx + (rx - lx)) with
  | s -> if PairSet.mem (lx, rx) s then 1 else 0
  | exception Invalid_argument _ -> 0

(*This should just be a fold over the set array really*)
let rec find_over_grid acc sets idx = function
  | [] -> acc
  | s :: rest ->
      let row_count =
        PairSet.fold (fun pair acc -> acc + find_square sets idx pair) s 0
      in
      find_over_grid (acc + row_count) sets (idx + 1) rest

(*Part 2, with this approach, is not terribly different but the possible pairs become every other tree to the right of the particular element
The algorithm becomes similar to the first one described, but instead of scanning just that row for more #'s the rest of the grid would be filtered 
for #'s who's column index is > than the current element, and the grid check changes slightly. A penny smart and a pound daft I'm afriad ;)
*)

let rec get_grid

let () =
  let ic = open_in "input.txt" in
  let rec build_list l =
    match input_line ic with
    | line -> build_list (line :: l)
    | exception End_of_file ->
        close_in ic;
        List.rev l
  in
  let grid = List.map String.to_list (build_list []) in
  let sets =
    List.fold_left
      (fun acc row -> (find_tree_pairs_in_row row |> PairSet.of_list) :: acc)
      [] grid
    |> Array.of_list
  in
  let total = find_over_grid 0 sets 0 (Array.to_list sets) in
  printf "%d" total
