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

let get_grid grid =
  let go list =
    list
    |> List.mapi (fun i c -> if c = '#' then Some i else None)
    |> List.filter_map Fun.id
  in
  List.mapi (fun i l -> List.map (fun x -> (i, x)) (go l)) grid |> List.concat

let get_trees_to_the_right (x, y) grid =
  PairSet.filter (fun (x1, y1) -> x1 > x) grid

let get_vector (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

let check_box grid (x1, y1) (x2, y2) =
  let r1, r2 = get_vector (x1, y1) (x2, y2) in
  if
    PairSet.mem (x1 + r2, y1 - r1) grid
    && PairSet.mem (x2 + r2, y2 - r1) grid
    && r2 >= 0
  then 1
  else 0

let check_boxes_of_tree grid tree =
  let candidates = get_trees_to_the_right tree grid in
  List.fold_right ( + )
    (List.map
       (fun candidate -> check_box grid tree candidate)
       (PairSet.to_list candidates))
    0

let () =
  let ic = open_in "input.txt" in
  let rec build_list l =
    match input_line ic with
    | line -> build_list (line :: l)
    | exception End_of_file ->
        close_in ic;
        List.rev l
  in

  (*part 1*)
  let grid = List.map String.to_list (build_list []) in
  let sets =
    List.fold_left
      (fun acc row -> (find_tree_pairs_in_row row |> PairSet.of_list) :: acc)
      [] grid
    |> Array.of_list
  in
  let total = find_over_grid 0 sets 0 (Array.to_list sets) in
  printf "Part 1: %d\n" total;
  (*part 2*)
  let grid' = PairSet.of_list (get_grid grid) in
  let totals =
    List.map
      (fun tree -> check_boxes_of_tree grid' tree)
      (PairSet.to_list grid')
  in
  printf "Part 2: %d \n" (List.fold_right ( + ) totals 0)
