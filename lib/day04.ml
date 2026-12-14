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

  Fun.with_return (fun return ->
      List.to_iter chunks
      |> Iter.flat_map
           (Iter.of_list
           %> Iter.filter_mapi (fun i c ->
               match c with Some c -> Some (i, c) | _ -> None))
      |> Iter.fold2
           (fun positions i c ->
             positions.(i) <-
               (match positions.(i) with
               | Some c' when not (Lib.equal_colour c c') -> return None
               | _ -> Some c);
             positions)
           (Array.make length None)
      |> Option.some)

let part_1 inp =
  Iter.of_list inp
  |> Iter.map (fun pattern ->
      Iter.int_range ~start:1 ~stop:(List.length pattern)
      |> Iter.filter_map (fun length -> try_barcode_of_length ~length pattern)
      |> Iter.head_exn |> Array.length)
  |> Iter.sum |> Printf.printf "%d\n"

let part_2 inp = List.concat inp |> List.singleton |> part_1
