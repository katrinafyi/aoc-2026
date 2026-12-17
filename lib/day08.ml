open Containers
open Fun.Infix
open Lib

type t = { seed : string; start : int; len : int } [@@deriving show]

let parse =
  Iter.intersperse "\n" %> Iter.concat_str %> fun s ->
  Scanf.sscanf s "%_s@: %s@\n%_s@: %d %_s@: %d" (fun seed start len ->
      let start = start - 1 in
      { seed; start; len })

let triangular n = n * (n + 1) / 2

(** ZERO-indexed triangular root + remainder.

    That is, if [snd] is [0], then the number is triangular, and if [fst] is
    [0], then that is the first row of the triangle. *)
let triangular_root_rem x =
  let root =
    let x = float_of_int x in
    (sqrt ((8. *. x) +. 1.) -. 1.) /. 2.
  in
  let floor_root = int_of_float root in
  (floor_root, x - triangular floor_root)

(** Sequence without reversing of copied chunks: {:https://oeis.org/A051162}.
    Sequence {i with} reversing of chunks: {:https://oeis.org/A294317}. *)

(** In AOC context, index of source character for the given step and offset.
    ZERO-indexed.

    {v
    Triangle begins:
       0;
       2,  1;
       4,  3,  2;
       6,  5,  4,  3;
    v} *)
let a294317 (n, k) = (2 * n) - k

let rec solve_at seed i =
  if i < String.length seed then String.get seed i
  else solve_at seed (a294317 (triangular_root_rem (i - String.length seed)))

let print_initial_steps ({ seed; start; len } as inp) =
  pp Format.stdout inp;
  Iter.iterate (( + ) 1) 0
  |> Iter.take 10
  |> Iter.iter (fun step ->
      Iter.int_range ~start:0 ~stop:(String.length seed + triangular step - 1)
      |> Iter.map (solve_at seed)
      |> Iter.to_str |> print_endline)

let print_initial_triangular_roots inp =
  List.init 20 triangular_root_rem
  |> List.iteri (fun i x ->
      Printf.printf "%d: %s\n" i ([%derive.show: int * int] x))

let part_1 pw =
  String.init pw.len (( + ) pw.start %> solve_at pw.seed) |> print_endline

(** yippee *)
let part_2 pw = part_1 { pw with start = pw.start + 100000000000000 }
