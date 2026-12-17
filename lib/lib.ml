open Containers
open Fun.Infix

module Point = struct
  type t = int * int [@@deriving show, eq, ord]

  let of_string =
    String.split_on_char ',' %> function
    | [ a; b ] -> (int_of_string (String.trim a), int_of_string (String.trim b))
    | _ -> invalid_arg "Point.of_string"

  let map f = Pair.map_same2 f
  let neg = Pair.map_same Int.neg
  let add = Pair.map_same2 Int.add
  let sub = Pair.map_same2 Int.sub
  let half = Pair.map_same (fun x -> x / 2)
  let double = Pair.map_same (Int.mul 2)
  let rotate_right (dr, dc) = (dc, -dr)
  let manhattan (r, c) = Int.abs r + Int.abs c

  let to_complex (re, im) =
    let re = float_of_int re and im = float_of_int im in
    Complex.{ re; im }

  let iter_with_manhattan_dist n =
    let base =
      Iter.int_range ~start:0 ~stop:n |> Iter.map (fun i -> (i, n - i))
    in
    Iter.append_l
      [
        base;
        Iter.map rotate_right base;
        Iter.map (rotate_right %> rotate_right) base;
        Iter.map (rotate_right %> rotate_right %> rotate_right) base;
      ]

  type dir = Up | Right | Down | Left [@@deriving show { with_path = false }]

  let up = (-1, 0)
  let right = rotate_right up
  let down = rotate_right right
  let left = rotate_right down
  let dirs = [ Up; Right; Down; Left ]
  let dir = function Up -> up | Right -> right | Down -> down | Left -> left
  let dir_move d x = add (dir d) x
end

module PointSet : sig
  type elt = Point.t
  (** @canonical Aoc_2026.Lib.Point.t *)

  include Set.S with type t = Set.Make(Point).t and type elt := elt
end =
  Set.Make (Point)

module IntSet = Set.Make (Int)
module StringSet = Set.Make (String)
module StringMap = Map.Make (String)

type colour = O | Y | G | B | V | R [@@deriving show, eq, ord]

let colour_of_char = function
  | 'r' -> Some R
  | 'o' -> Some O
  | 'y' -> Some Y
  | 'g' -> Some G
  | 'b' -> Some B
  | 'v' -> Some V
  | _ -> None

let seq_take_drop_while f =
  let rec go taken xs : _ list * _ Seq.t =
    match xs () with
    | Seq.Cons (x, rest) when f x -> go (x :: taken) rest
    | rest -> (List.rev taken, fun () -> rest)
  in
  go []

let iter_fold_result (f : 'acc -> 'a -> ('b, 'err) result) acc it :
    ('acc, 'err) result =
  Fun.with_return (fun return ->
      it
      |> Iter.fold
           (fun acc x ->
             match f acc x with Result.Ok acc -> acc | err -> return err)
           acc
      |> Result.ok)

let rec ktree_scan (f : 'acc -> 'a -> 'acc) acc (tree : 'a CCKTree.t) :
    'acc CCKTree.t =
 fun () ->
  match tree () with
  | `Nil -> `Nil
  | `Node (x, children) ->
      let acc = f acc x in
      `Node (acc, List.map (ktree_scan f acc) children)

let assoclist_union f =
  List.join_by fst fst ~merge:(fun k (_, l) (_, r) -> Some (k, f l r))
