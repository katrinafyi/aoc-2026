open Containers
open Fun.Infix
open Lib

type t = PointSet.t

let parse =
  Iter.zip_i
  %> Iter.flat_map (fun (r, row) ->
      Iter.of_str row
      |> Iter.filter_mapi (fun c -> function '#' -> Some (r, c) | _ -> None))
  %> PointSet.of_iter

(** Returns coordinates of a square, if it exists. *)
let has_square ~allow_rotation ~grid a b =
  let offset = Point.sub a b |> Point.rotate_right in

  let rotation_correct = allow_rotation || fst offset = 0 || snd offset = 0 in

  let coords = PointSet.of_list [ a; b ] in
  let coords = PointSet.union coords (PointSet.map (Point.add offset) coords) in
  Option.return_if
    (rotation_correct
    && PointSet.cardinal coords = 4
    && PointSet.subset coords grid)
    coords

let both allow_rotation inp =
  (* we need to iterate all pairs to handle both possible flips *)
  Iter.product (PointSet.to_iter inp) (PointSet.to_iter inp)
  |> Iter.filter_map (Fun.uncurry (has_square ~allow_rotation ~grid:inp))
  |> Iter.sort_uniq ~cmp:PointSet.compare

let part_1 inp = both false inp |> Iter.length |> Printf.printf "%d\n"
let part_2 inp = both true inp |> Iter.length |> Printf.printf "%d\n"
