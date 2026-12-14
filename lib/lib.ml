open Containers
open Fun.Infix

module IntPair = struct
  type t = int * int [@@deriving show, eq, ord]

  let add = Pair.map2 Int.add Int.add
  let sub = Pair.map2 Int.sub Int.sub
  let rotate_right (dr, dc) = (dc, -dr)
end

module Grid = Set.Make (IntPair)

type colour = O | Y | G | B | V | R [@@deriving show, eq, ord]

let colour_of_char = function
  | 'r' -> Some R
  | 'o' -> Some O
  | 'y' -> Some Y
  | 'g' -> Some G
  | 'b' -> Some B
  | 'v' -> Some V
  | _ -> None

let iter_fold_result (f : 'acc -> 'a -> ('b, 'err) result) acc it :
    ('acc, 'err) result =
  Fun.with_return (fun return ->
      it
      |> Iter.fold
           (fun acc x ->
             match f acc x with Result.Ok acc -> acc | err -> return err)
           acc
      |> Result.ok)
