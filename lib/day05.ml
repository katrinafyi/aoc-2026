open Containers
open Fun.Infix

module Button = struct
  type t =
    | Mul of int
    | Div of int
    | Append of int
    | Replace of char * char
    | Oct
  [@@deriving eq, show, ord]

  let of_string s =
    let s = s |> String.filter (not % String.contains "[]") in
    let non_digits = s |> String.filter (not % Char.is_digit_ascii) in
    let operands =
      s
      |> String.drop_while (not % Char.is_digit_ascii)
      |> String.split ~by:"->"
      |> List.filter_map int_of_string_opt
    in
    let char n = string_of_int n |> Fun.flip String.get 0 in
    match (non_digits, operands) with
    | "oct", [] -> Oct
    | "bksp", [] -> Div 10
    | "*", [ x ] -> Mul x
    | "/", [ x ] -> Div x
    | "->", [ a; b ] -> Replace (char a, char b)
    | "", [ x ] -> Append x
    | _ -> invalid_arg "Button.of_string"

  let apply = function
    | Mul x -> Int.mul x
    | Div x -> Fun.flip Int.div x
    | Append x -> fun y -> (10 * y) + x
    | Replace (x1, x2) ->
        string_of_int
        %> String.map (fun c -> if Char.equal c x1 then x2 else c)
        %> int_of_string
    | Oct -> Printf.sprintf "%o" %> int_of_string
end

type t = Button.t list

let parse =
  Iter.flat_map_l (String.split_on_char ' ' %> List.map Button.of_string)
  %> List.of_iter

let button_tree buttons ?(filter = Fun.const true) : int CCKTree.t =
  let rec inner n : _ CCKTree.t list =
    buttons
    |> List.map (fun b () ->
        let n = Button.apply b n in
        if filter n then `Node (n, inner n) else `Nil)
  in
  CCKTree.node 0 (inner 0)

let sum_of_unique =
  Iter.sort_uniq ~cmp:Int.compare %> Iter.sum %> Printf.printf "%d\n"

let part_1 inp =
  button_tree inp
  |> CCKTree.cut_depth 4 (* +1 due to root level *)
  |> Fun.flip CCKTree.iter |> sum_of_unique

let part_2 inp =
  let pset = CCKTree.set_of_cmp ~cmp:Int.compare () in
  button_tree inp ~filter:(fun n -> n < 10_000)
  |> CCKTree.bfs ~pset |> Seq.to_iter |> sum_of_unique
