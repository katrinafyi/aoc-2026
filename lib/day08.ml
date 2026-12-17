open Containers
open Fun.Infix
open Lib

type t = Password_info of { seed : string; start : int; len : int }
[@@deriving show]

let parse =
  Iter.intersperse "\n" %> Iter.concat_str %> fun s ->
  Scanf.sscanf s "%_s@: %s@\n%_s@: %d %_s@: %d" (fun seed start len ->
      let start = start - 1 in
      Password_info { seed; start; len })

(** Sequence without reversing of copied chunks: {:https://oeis.org/A051162}

    Sequence {i with} reversing of chunks: {:https://oeis.org/A294317} *)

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

let part_1 (Password_info { seed; start; len }) =
  let seed_len = String.length seed in
  let rec go i =
    if i < seed_len then String.get seed i
    else go (a294317 (triangular_root_rem (i - seed_len)))
  in
  Iter.iterate (( + ) 1) 0
  |> Iter.take 10
  |> Iter.iter (fun step ->
      Iter.int_range ~start:0 ~stop:(seed_len + triangular step - 1)
      |> Iter.map go |> Iter.to_str |> print_endline)

let part_2 inp =
  pp Format.stdout inp;
  List.init 20 triangular_root_rem
  |> List.iteri (fun i x ->
      Printf.printf "%d: %s\n" i ([%derive.show: int * int] x))
