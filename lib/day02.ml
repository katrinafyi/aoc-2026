open Containers
open Fun.Infix

type colour = O | Y | G | B | V | R [@@deriving show, eq, ord]
type t = colour list

let colour_of_char = function
  | 'r' -> Some R
  | 'o' -> Some O
  | 'y' -> Some Y
  | 'g' -> Some G
  | 'b' -> Some B
  | 'v' -> Some V
  | _ -> None

let parse =
  Iter.flat_map Iter.of_str %> Iter.filter_map colour_of_char %> Iter.to_list

let pattern = Seq.cycle (Seq.of_list [ R; O; Y; G; B; V ])

let seq_take_drop_while f =
  let rec go taken xs : _ list * _ Seq.t =
    match xs () with
    | Seq.Cons (x, rest) when f x -> go (x :: taken) rest
    | rest -> (List.rev taken, fun () -> rest)
  in
  go []

let both inp =
  let tape, passed_lengths =
    List.fold_left_map
      (fun tape colour ->
        (* always advance at least one position *)
        let passed, tape =
          tape |> Seq.drop 1
          |> seq_take_drop_while (fun x -> not (equal_colour colour x))
        in
        (tape, List.length passed + 1))
      pattern inp
  in

  List.to_iter passed_lengths |> Iter.sum

let part_1 inp = both inp |> Printf.printf "%d\n"

let part_2 inp =
  let inp = List.sort (Ord.opp compare_colour) inp in
  (* List.iter (show_colour %> print_endline) inp; *)
  both inp |> Printf.printf "%d\n"
