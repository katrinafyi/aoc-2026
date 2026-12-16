open Containers
open Fun.Infix
open Lib

module Equation = struct
  type 'a t = ('a * float) list * float
  (** [(a, b)] represents [ax = b]. *)

  let vars : 'a t -> 'a list = fun (a, _) -> List.map fst a
end

module Fact = struct
  type relation =
    | At of Point.t
    | Add of string * Point.t
    | Mid of string * string
  [@@deriving show]

  let relation_of_string =
    String.split_on_char ' ' %> function
    | [ "at"; pos ] -> At (Point.of_string pos)
    | [ off; "from"; a ] -> Add (a, Point.of_string off)
    | [ "between"; a; "and"; b ] -> Mid (a, b)
    | _ -> invalid_arg "Location.of_string"

  type t = Fact of string * relation

  let of_string =
    String.Split.left_exn ~by:" is " %> fun (a, loc) ->
    Fact (a, relation_of_string loc)

  type dim = X | Y
  type equation = (string * dim) Equation.t

  let to_equation (Fact (lhs, rel)) : equation list =
    (match rel with
      | At (x, y) ->
          ( ([ ((lhs, X), 1.) ], float_of_int x),
            ([ ((lhs, Y), 1.) ], float_of_int y) )
      | Add (a, (dx, dy)) ->
          ( ([ ((lhs, X), -1.); ((a, X), 1.) ], -.float_of_int dx),
            ([ ((lhs, Y), -1.); ((a, Y), 1.) ], -.float_of_int dy) )
      | Mid (a, b) ->
          ( ([ ((lhs, X), -1.); ((a, X), 0.5); ((b, X), 0.5) ], 0.),
            ([ ((lhs, Y), -1.); ((a, Y), 0.5); ((b, Y), 0.5) ], 0.) ))
    |> fun (x, y) -> [ x; y ]
end

type t = Fact.t list

let parse = Iter.map Fact.of_string %> List.of_iter

let both inp =
  let equations = inp |> List.flat_map Fact.to_equation in
  let index = Hashtbl.create 16 in
  let var_i k =
    Hashtbl.get_or_add index ~f:(fun _ -> Hashtbl.length index + 1) ~k
  in
  equations |> List.iter (Equation.vars %> List.iter (var_i %> ignore));

  let num_vars = Hashtbl.length index and num_eqns = List.length equations in
  let mat = Lacaml.D.Mat.make num_eqns num_vars 0. in
  let rhs = Lacaml.D.Mat.make num_vars 1 0. in

  equations
  |> List.iteri (fun r (coeffs, const) ->
      (* 1-indexing :(( *)
      let r = r + 1 in
      rhs.{r, 1} <- const;
      coeffs |> List.iter (fun (v, coeff) -> mat.{r, var_i v} <- coeff));

  (* Double-precision GEneral matrix Least Squares *)
  Lacaml.D.gels mat rhs;

  fun needle ->
    let x, y = (rhs.{var_i (needle, X), 1}, rhs.{var_i (needle, Y), 1}) in
    Printf.printf "%f,%f\n" x y;
    Printf.printf "%.0f,%.0f\n" x y

let part_1 inp = both inp "SHOVEL"
let part_2 inp = both inp "X"
