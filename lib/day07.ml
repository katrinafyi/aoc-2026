open Containers
open Fun.Infix
open Lib

module Location = struct
  type t =
    | At of Point.t
    | Add of string * Point.t
    | Half of string * string
    | Double of string * string
  [@@deriving show]

  let of_string =
    String.split_on_char ' ' %> function
    | [ "at"; pos ] -> At (Point.of_string pos)
    | [ off; "from"; a ] -> Add (a, Point.of_string off)
    | [ "between"; a; "and"; b ] -> Half (a, b)
    | _ -> invalid_arg "Location.of_string"

  let mentions = function
    | Add (a, _) -> [ a ]
    | Half (a, b) | Double (a, b) -> [ a; b ]
    | _ -> []

  let apply ~get = function
    | At pos -> pos
    | Add (a, d) -> Point.add d (get a)
    | Half (a, b) ->
        let a = get a and b = get b in
        Point.(add a (half (sub b a)))
    | Double (a, b) ->
        let a = get a and b = get b in
        Point.(add b (sub b a))
end

module Fact = struct
  type t = Fact of string * Location.t [@@deriving show]

  let of_string =
    String.Split.left_exn ~by:" is " %> fun (a, loc) ->
    Fact (a, Location.of_string loc)

  (** Returns [(key,dep)] pairs. *)
  let order (Fact (a, loc)) = Location.mentions loc |> List.map (Pair.make a)

  let infer (Fact (x, loc)) =
    match loc with
    | At _ -> []
    | Add (a, d) -> [ Fact (a, Add (x, Point.neg d)) ]
    | Half (a, b) -> [ Fact (a, Double (b, x)); Fact (b, Double (a, x)) ]
    | Double (a, b) -> [ Fact (a, Double (x, b)); Fact (b, Half (a, x)) ]

  let to_pair (Fact (a, b)) = (a, b)
end

type t = Fact.t list

let parse = Iter.map Fact.of_string %> List.of_iter

let ktree_of_adj adj pos : _ CCKTree.t =
  let rec inner pos =
    adj pos |> List.map (fun pos () -> `Node (pos, inner pos))
  in
  CCKTree.node pos (inner pos)

let worklist facts (known, seen) =
  let next_key, recipe =
    Hashtbl.to_iter facts
    |> Iter.filter_map (fun (a, recipes) ->
        recipes
        |> List.find_opt (Location.mentions %> List.for_all (Hashtbl.mem known))
        |> Option.map (Pair.make a))
  |> Iter.find_pred_exn (fst %> Fun.flip StringSet.mem seen %> not)
  in
              Location.apply ~get:(Hashtbl.find known) recipe
              |> Hashtbl.replace known next_key;
              (known, StringSet.add next_key seen)

let part_1 inp =
  let inp = inp @ List.flat_map Fact.infer inp in
  let facts =
    inp |> List.map Fact.to_pair
    |> List.map (Pair.map_snd List.singleton)
    |> Hashtbl.of_list_with ~f:(fun _ -> ( @ ))
  in
  let deps =
    inp |> List.flat_map Fact.order
    |> List.map (Pair.map_snd StringSet.singleton)
    |> Hashtbl.of_list_with ~f:(fun _ -> StringSet.union)
  in
  let ktree =
    ktree_of_adj
      (fun k ->
        match Hashtbl.find_opt deps k with
        | Some deps -> StringSet.to_list deps
        | None when String.equal k "beginning" ->
            inp |> List.map Fact.to_pair |> List.map fst
        | None -> [])
      "SHOVEL"
  in
  let pset = CCKTree.set_of_cmp ~cmp:String.compare () in
  let topo_order =
    CCKTree.dfs ~pset ktree |> Seq.to_iter
    |> Iter.filter_map (function `Exit x -> Some x | _ -> None)
    |> Iter.to_list
  in

  let known = Hashtbl.create 10 in
  topo_order
  |> List.iter (function
    | "beginning" -> ()
    | key ->
        print_endline key;
        Hashtbl.find facts key
        |> List.iter (fun location ->
            try
              Location.apply ~get:(Hashtbl.find known) location
              |> Hashtbl.replace known key
            with e -> ()));
  Hashtbl.find known "SHOVEL" |> Point.pp Format.stdout

let part_2 _ = ()
