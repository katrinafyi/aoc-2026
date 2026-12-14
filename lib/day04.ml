open Containers
open Fun.Infix

type t = Lib.colour option list list

let parse =
  Iter.map
    (Iter.of_str
    %> Iter.filter (Fun.or_pred (Char.equal '?') Char.is_lowercase_ascii)
    %> Iter.map Lib.colour_of_char
    %> Iter.to_list)
  %> Iter.to_list

let try_barcode_of_length ~length pattern =
  let chunks = List.chunks length pattern in

  Fun.with_return (fun ret ->
      let positions = Array.make length None in
      chunks
      |> List.iter
           (List.iteri (fun i c ->
                positions.(i) <-
                  (match (c, positions.(i)) with
                  | Some c, Some c' when not (Lib.equal_colour c c') -> ret None
                  | None, c' -> c'
                  | _ -> c)));
      Some (Array.to_list positions))

let part_1 inp =
  Iter.of_list inp
  |> Iter.map (fun pattern ->
      Iter.int_range ~start:1 ~stop:(List.length pattern)
      |> Iter.filter_map (fun length -> try_barcode_of_length ~length pattern)
      |> Iter.head_exn |> List.length)
  |> Iter.sum |> Printf.printf "%d\n"

let part_2 inp = List.concat inp |> List.singleton |> part_1
