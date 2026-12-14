open Containers
open Fun.Infix

module IntPair = struct
  type t = int * int [@@deriving show, eq, ord]

  let add = Pair.map2 Int.add Int.add
  let sub = Pair.map2 Int.sub Int.sub
  let rotate_right (dr, dc) = (dc, -dr)
end

module Grid : sig
  type elt = IntPair.t
  (** @canonical Aoc_2026.Lib.IntPair.t *)

  include Set.S with type t = Set.Make(IntPair).t and type elt := elt
end =
  Set.Make (IntPair)

module IntSet = Set.Make (Int)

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
