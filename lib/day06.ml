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

let single_source_shortest_path ktree =
  let pset = CCKTree.set_of_cmp ~cmp:CCOrd.(map fst string) () in
  ktree
  |> Lib.ktree_scan (fun (_, d) x -> (x, d + 1)) ("", -1)
  |> CCKTree.bfs ~pset %> Seq.to_iter %> Hashtbl.of_iter

let n_source_shortest_path ktrees =
  let distances = ktrees |> List.map single_source_shortest_path in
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

let extend_known_points adj (known, seen) =
  let base, base_pos =
    Hashtbl.to_iter known
    |> Iter.filter (snd %> Lib.Grid.cardinal %> ( = ) 1)
    |> Iter.find_pred_exn (fst %> Fun.flip Lib.StringSet.mem seen %> not)
  in
  let base_pos = Lib.Grid.min_elt base_pos in
  n_source_shortest_path [ ktree_of_adj (Hashtbl.find adj) base ]
  |> Hashtbl.to_iter
  |> Iter.map (fun (pos, dists) ->
      ( pos,
        dists
        |> List.map (fun d ->
            Lib.IntPair.(iter_with_manhattan_dist d |> Iter.map (add base_pos))
            |> Lib.Grid.of_iter)
        |> List.reduce_exn Lib.Grid.inter ))
  |> Hashtbl.add_iter_with ~f:(fun _ -> Lib.Grid.inter) known;
  (known, Lib.StringSet.add base seen)

let rec part_2 inp =
  let adj = adjmap_of_edges inp in

  let known = [ ("1", (47, 30)); ("2", (29, 59)); ("3", (56, 35)) ]
  and needle = "2026" in

  let known =
    known |> List.map (Pair.map_snd Lib.Grid.singleton) |> Hashtbl.of_list
  in
  Iter.iterate (extend_known_points adj) (known, Lib.StringSet.empty)
  |> Iter.find_map (fun (known, seen) ->
      Hashtbl.find_opt known needle
      |> Option.filter (Lib.Grid.cardinal %> ( = ) 1)
      |> Option.flat_map Lib.Grid.min_elt_opt)
  |> Option.get
  |> Lib.IntPair.pp Format.stdout
