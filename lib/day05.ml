open Containers
open Fun.Infix

module Button = struct
  type t =
    | Mul of int
    | Div of int
    | Append of int
    | Replace of char * char
    | Octal
    | Backspace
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
    | "oct", [] -> Octal
    | "bksp", [] -> Backspace
    | "*", [ x ] -> Mul x
    | "/", [ x ] -> Div x
    | "->", [ a; b ] -> Replace (char a, char b)
    | "", [ x ] -> Append x
    | _ -> invalid_arg "Button.of_string"

  let apply = function
    | Mul x -> Z.mul (Z.of_int x)
    | Div x -> Fun.flip Z.div (Z.of_int x)
    | Append x -> fun y -> Z.((~$10 * y) + ~$x)
    | Replace (x1, x2) ->
        Z.to_string
        %> String.map (fun c -> if Char.equal c x1 then x2 else c)
        %> Z.of_string_base 10
    | Octal -> Z.format "%o" %> Z.of_string_base 10
    | Backspace -> Fun.flip Z.div (Z.of_int 10)
end

type t = Button.t list

let parse =
  Iter.flat_map_l (String.split_on_char ' ' %> List.map Button.of_string)
  %> List.of_iter

let button_tree buttons ?(filter = Fun.const true) : Z.t CCKTree.t =
  let rec button_tree_inner n : _ CCKTree.t list =
    buttons
    |> Iter.map (fun b () ->
        let n = Button.apply b n in
        if filter n then `Node (n, button_tree_inner n) else `Nil)
    |> Iter.to_list
  in
  CCKTree.node Z.zero (button_tree_inner Z.zero)

let count_of_unique it =
  it
  |> Iter.sort_uniq ~cmp:Z.compare
  |> Iter.fold Z.add Z.zero |> Z.to_string |> print_endline

let part_1 inp =
  button_tree (List.to_iter inp)
  |> CCKTree.cut_depth 4 (* +1 due to root level *)
  |> Fun.flip CCKTree.iter |> count_of_unique

let part_2 inp =
  let pset = CCKTree.set_of_cmp ~cmp:Z.compare () in
  button_tree (List.to_iter inp) ~filter:(fun n -> Z.(lt n ~$10_000))
  |> CCKTree.bfs ~pset |> Seq.to_iter |> count_of_unique
