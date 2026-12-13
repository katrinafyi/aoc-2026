open Containers
open Fun.Infix

type t = int list

let parse = Iter.filter_map Int.of_string %> Iter.to_list

let both order inp =
  let counts =
    List.to_iter inp
    |> Iter.map (Fun.flip Pair.make 1)
    |> Hashtbl.of_iter_with ~f:(Fun.const Int.add)
  in

  let cmp (type a) : (a * int) Ord.t =
    Ord.map Pair.snd Ord.int
    |> match order with `Least_common -> Fun.id | `Most_common -> Ord.opp
  in

  Hashtbl.to_iter counts |> Iter.sort ~cmp |> Iter.take 3 |> Iter.map fst
  |> Iter.fold Int.mul 1 |> Printf.printf "%d\n"

let part_1 = both `Most_common
let part_2 = both `Least_common
