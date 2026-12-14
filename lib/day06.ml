open Containers
open Fun.Infix

type t = (int * int) list

let parse =
  Iter.flat_map_l
    (String.Split.left ~by:"-"
    %> Option.map_or ~default:[] (fun (a, b) ->
        String.split_on_char ',' b |> List.map int_of_string
        |> List.map (Pair.make (int_of_string a))))
  %> List.of_iter

let adjmap_of_edges inp =
  let edges =
    Iter.of_list inp |> Iter.append (Iter.of_list inp |> Iter.map Pair.swap)
  in
  let adjacencies =
    Iter.group_join_by Pair.fst (Iter.map fst edges) edges
    |> Iter.map (Pair.map_snd (List.map snd))
  in
  Hashtbl.of_iter adjacencies

let ktree_of_adjmap adj pos : _ CCKTree.t =
  let rec inner (pos, d) =
    Hashtbl.find adj pos
    |> List.map (fun pos () -> `Node ((pos, d + 1), inner (pos, d + 1)))
  in
  CCKTree.node (pos, 0) (inner (pos, 0))

let triangulate adj (bases : int list) (predicate : int list -> bool) =
  let pset = CCKTree.set_of_cmp ~cmp:CCOrd.(map fst int) () in
  Iter.of_list bases
  |> Iter.flat_map (ktree_of_adjmap adj %> CCKTree.bfs ~pset %> Seq.to_iter)
  |> Iter.group_join_by Pair.fst (Hashtbl.keys adj)
  |> Iter.find (function
    | pos, vals when predicate (List.map snd vals) -> Some pos
    | _ -> None)

let part_1 inp =
  let adj = adjmap_of_edges inp in
  let corners =
    Hashtbl.to_list adj
    |> List.filter_map (fun (k, succs) ->
        Option.return_if (List.length succs = 2) k)
  in
  triangulate adj corners
    (List.sort_uniq ~cmp:Int.compare %> List.length %> Int.equal 1)
  |> Option.get |> Printf.printf "%d\n"

let part_2 inp = ()
