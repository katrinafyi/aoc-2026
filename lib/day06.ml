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

let ktree_of_adjmap adj pos : (_ * int) CCKTree.t =
  let rec inner (pos, d) =
    Hashtbl.find adj pos
    |> List.map (fun pos () -> `Node ((pos, d + 1), inner (pos, d + 1)))
  in
  CCKTree.node (pos, 0) (inner (pos, 0))

let triangulate adj (bases : string list)
    (predicate : string -> int list -> bool) =
  let pset = CCKTree.set_of_cmp ~cmp:CCOrd.(map fst string) () in
  let distances =
    bases
    |> List.map
         (ktree_of_adjmap adj %> CCKTree.bfs ~pset %> Seq.to_iter
        %> Hashtbl.of_iter)
  in
  Hashtbl.keys adj
  |> Iter.find (fun pos ->
      let dists = distances |> List.map (Fun.flip Hashtbl.find pos) in
      Option.return_if (predicate pos dists) (pos, dists))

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
  triangulate adj corners (fun _ ds -> List.for_all (Int.equal (List.hd ds)) ds)
  |> Option.get |> fst |> print_endline

let rec part_2 inp =
  let adj = adjmap_of_edges inp in

  let known =
    [
      ("1", (47, 30));
      ("2", (29, 59));
      ("3", (56, 35));
      ("1099", (57, 58));
      ("1182", (51, 35));
      ("527", (34, 29));
    ]
  in

  Iter.singleton "2026"
  |> Iter.iter (fun needle ->
      (* let known = [ ("1", (11, 20)); ("2", (10, 22)); ("3", (12, 20)) ] *)
      (* and needle = "7" in *)
      let dists_from_known =
        triangulate adj (List.map fst known) (fun id _ ->
            String.equal id needle)
        |> Option.get |> snd
      in
      print_endline ([%derive.show: int list] dists_from_known);

      let candidate_coords =
        List.combine (List.map snd known) dists_from_known
        |> List.map (fun (base, d) ->
            Lib.IntPair.(iter_with_manhattan_dist d |> Iter.map (add base))
            |> Lib.Grid.of_iter)
        |> List.reduce_exn Lib.Grid.inter
      in
      if Lib.Grid.cardinal candidate_coords = 1 then begin
        Printf.printf "(%S, " needle;
        Lib.Grid.iter (Lib.IntPair.show %> print_string) candidate_coords;
        print_endline ")"
      end
      else ())
