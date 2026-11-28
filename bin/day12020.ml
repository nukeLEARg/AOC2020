open Core
open Advent
module IntSet = Set.Make (Int)

let find_pair target lst =
  let rec aux seen = function
    | [] -> None
    | x :: xs ->
      let complement = target - x in
      if Set.mem seen complement then Some (complement, x) else aux (Set.add seen x) xs
  in
  aux IntSet.empty lst
;;

let find_triplet target lst =
  let rec aux = function
    | [] -> None
    | x :: xs ->
      (match find_pair (target - x) xs with
       | Some (y, z) -> Some (x, y, z)
       | None -> aux xs)
  in
  aux lst
;;

let () =
  let lines = read_lines "./inputs/dXX/bot.txt" |> List.map ~f:int_of_string in
  let res =
    match find_pair 2020 lines with
    | Some (x, y) -> x * y
    | None -> 0
  in
  let res2 =
    match find_triplet 2020 lines with
    | Some (x, y, z) -> x * y * z
    | None -> 0
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
