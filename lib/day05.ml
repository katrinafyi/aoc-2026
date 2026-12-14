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
    | Noop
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
    | Noop -> Fun.id
end

module ButtonSet = Set.Make (Button)

type t = ButtonSet.t

let parse =
  Iter.flat_map_l (String.split_on_char ' ' %> List.map Button.of_string)
  %> ButtonSet.of_iter

let button_tree buttons : Button.t CCKTree.t =
  let rec button_tree_inner () : Button.t CCKTree.t list =
    buttons
    |> Iter.map (fun b () -> `Node (b, button_tree_inner ()))
    |> Iter.to_list
  in
  CCKTree.node Button.Noop (button_tree_inner ())

let rec ktree_scan (f : 'acc -> 'a -> 'acc) acc (tree : 'a CCKTree.t) :
    'acc CCKTree.t =
 fun () ->
  match tree () with
  | `Nil -> `Nil
  | `Node (x, children) ->
      let acc = f acc x in
      `Node (acc, List.map (ktree_scan f acc) children)

let part_1 inp =
  button_tree (ButtonSet.to_iter inp)
  |> CCKTree.cut_depth 4 (* +1 due to Noop level *)
  |> ktree_scan (Fun.flip Button.apply) Z.zero
  |> Fun.flip CCKTree.iter
  |> Iter.sort_uniq ~cmp:Z.compare
  |> Iter.fold Z.add Z.zero |> Z.to_string |> print_endline

module ZSet = Set.Make (Z)

let last_of_iter (it : 'a Iter.t) : 'a option =
  let last = ref None in
  Iter.iter (fun x -> last := Some x) it;
  !last

let part_2 inp =
  Iter.unfoldr (fun new_nums ->
      let new_nums = ZSet.to_iter new_nums |> Iter.flat_map

    )
  (ZSet.singleton Z.zero)
