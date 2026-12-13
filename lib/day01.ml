open Containers
open Fun.Infix

type t = int list

let parse = Iter.filter_map Int.of_string %> Iter.to_list
let part_1 = List.iter (Printf.printf "%d\n")
let part_2 _ = failwith ""
