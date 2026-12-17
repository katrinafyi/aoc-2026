open Containers
open Fun.Infix
open Lib

module Pcb = struct
  type t = {
    rows : int; [@default 0]
    cols : int; [@default 0]
    blocked : PointSet.t; [@default PointSet.empty] [@opaque]
    conns : (Point.t * Point.t, unit) Hashtbl.t;
        [@default Hashtbl.create 16] [@opaque]
  }
  [@@deriving show, make]

  let set_conn pcb a b = (Hashtbl.replace pcb.conns) (a, b) ()

  let get_conn pcb a b =
    Hashtbl.mem pcb.conns (a, b) || Hashtbl.mem pcb.conns (b, a)

  let blocked pcb a = PointSet.mem a pcb.blocked

  let char_adjs = function
    | 'F' -> Point.[ down; right ]
    | 'L' -> Point.[ up; right ]
    | '7' -> Point.[ left; down ]
    | 'J' -> Point.[ up; left ]
    | _ -> []

  let of_string =
    Iter.zip_i
    %> Iter.flat_map (fun (r, row) ->
        Iter.of_str row |> Iter.mapi (fun c -> Pair.make (r, c)))
    %> Iter.fold
         (fun pcb (((r, c) as pos), char) ->
           let rows = max pcb.rows (r + 1) and cols = max pcb.cols (c + 1) in
           let pcb = { pcb with rows; cols } in
           match char with
           | '#' -> { pcb with blocked = PointSet.add pos pcb.blocked }
           | char ->
               List.to_iter (char_adjs char)
               |> Iter.map (fun d -> (pos, Point.add pos d))
               |> Iter.iter (Fun.uncurry (set_conn pcb));
               pcb)
         (make ())

  let iter_coords { rows; cols } =
    Iter.product
      (Iter.int_range ~start:0 ~stop:(rows - 1))
      (Iter.int_range ~start:0 ~stop:(cols - 1))

  let pp fmt pcb =
    iter_coords pcb
    |> Iter.iter (fun pos ->
        let get d = get_conn pcb pos Point.(add pos d) in
        print_char
          (match Point.(get up, get right, get down, get left) with
          | true, true, false, false -> 'L'
          | false, true, true, false -> 'F'
          | false, false, true, true -> '7'
          | true, false, false, true -> 'J'
          | _ when blocked pcb pos -> '#'
          | _ -> '.');
        if snd pos = pcb.cols - 1 then print_newline ();
        ())
end

type t = Pcb.t

let parse = Pcb.of_string
let part_1 = Pcb.pp Format.stdout
let part_2 = Pcb.pp Format.stdout
