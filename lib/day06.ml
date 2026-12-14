open Containers
open Fun.Infix

type t = (string * string) list

let parse =
  Iter.flat_map_l
    (String.Split.left ~by:"-"
    %> Option.map_or ~default:[] (fun (a, b) ->
        String.split_on_char ',' b |> List.map (Pair.make a)))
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

let ktree_of_adj adj pos : _ CCKTree.t =
  let rec inner pos =
    adj pos |> List.map (fun pos () -> `Node (pos, inner pos))
  in
  CCKTree.node pos (inner pos)

let n_source_shortest_path ktrees =
  let pset = CCKTree.set_of_cmp ~cmp:CCOrd.(map fst string) () in
  let distances =
    ktrees
    |> List.map (Lib.ktree_scan (fun (_, d) x -> (x, d + 1)) ("", -1))
    |> List.map (CCKTree.bfs ~pset %> Seq.to_iter %> Hashtbl.of_iter)
  in
  Hashtbl.keys (List.hd distances)
  |> Iter.map (fun pos ->
      (pos, distances |> List.map (Fun.flip Hashtbl.find pos)))
  |> Hashtbl.of_iter

let part_1 inp =
  let adj = adjmap_of_edges inp in
  let corners =
    Hashtbl.to_list adj
    |> List.filter_map (fun (k, succs) ->
        Option.return_if (List.length succs = 2) k)
  in
  print_endline "corners:";
  List.iter print_endline corners;
  print_endline "soln:";
  corners
  |> List.map (ktree_of_adj (Hashtbl.find adj))
  |> n_source_shortest_path |> Hashtbl.to_iter
  |> Iter.find (function
    | pos, d :: ds when List.for_all (( = ) d) ds -> Some pos
    | _ -> None)
  |> Option.get |> print_endline

let find_constrained_points adj needle known =
  List.map fst known
  |> List.map (ktree_of_adj (Hashtbl.find adj))
  |> n_source_shortest_path |> Hashtbl.to_iter
  |> Iter.map (fun (pos, dists) ->
      let coords =
        List.combine (List.map snd known) dists
        |> List.map (fun (base, d) ->
            Lib.IntPair.(iter_with_manhattan_dist d |> Iter.map (add base))
            |> Lib.Grid.of_iter)
        |> List.reduce_exn Lib.Grid.inter
      in
      (pos, coords))
  |> Iter.filter_map (function
    | pos, coords when Lib.Grid.cardinal coords = 1 ->
        Some (pos, Lib.Grid.min_elt coords)
    | _ -> None)
  |> Iter.filter_mapi (fun i x ->
      (* we only need a few extra points *)
      Option.return_if (i < 10 || String.equal needle (fst x)) x)
  |> Iter.to_list

let rec part_2 inp =
  let adj = adjmap_of_edges inp in

  let known = [ ("1", (47, 30)); ("2", (29, 59)); ("3", (56, 35)) ]
  and needle = "2026" in

  Iter.iterate (find_constrained_points adj needle) known
  |> Iter.find
       (List.find_map (function
         | pos, coord when String.equal pos needle -> Some coord
         | _ -> None))
  |> Option.get
  |> Lib.IntPair.pp Format.stdout
