open Containers
open Fun.Infix

module IntPair = struct
  type t = int * int [@@deriving show]

  let equal = CCEqual.(pair int int)
  let compare = CCOrd.(pair int int)
  let add = Pair.map2 Int.add Int.add
  let sub = Pair.map2 Int.sub Int.sub
  let rotate_right (dr, dc) = (dc, -dr)
end

module Grid = Set.Make (IntPair)

type t = Grid.t

let parse =
  Iter.zip_i
  %> Iter.flat_map (fun (r, row) ->
      Iter.of_str row
      |> Iter.filter_mapi (fun c -> function '#' -> Some (r, c) | _ -> None))
  %> Grid.of_iter

(** Returns coordinates of a square, if it exists. *)
let has_square ~allow_rotation ~grid a b =
  let offset = IntPair.sub a b |> IntPair.rotate_right in

  let rotation_ok =
    if allow_rotation then true else fst offset = 0 || snd offset = 0
  in

  let coords =
    Grid.of_list [ a; b; IntPair.add a offset; IntPair.add b offset ]
  in
  Option.return_if
    (rotation_ok && (not (IntPair.equal a b)) && Grid.subset coords grid)
    coords

let both allow_rotation inp =
  Iter.product (Grid.to_iter inp) (Grid.to_iter inp)
  |> Iter.filter_map (Fun.uncurry (has_square ~allow_rotation ~grid:inp))
  |> Iter.sort_uniq ~cmp:Grid.compare

let part_1 inp = both false inp |> Iter.length |> Printf.printf "%d\n"
let part_2 inp = both true inp |> Iter.length |> Printf.printf "%d\n"
