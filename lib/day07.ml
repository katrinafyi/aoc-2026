open Containers
open Fun.Infix
open Lib

module Equation = struct
  type 'a t = ('a * Complex.t) list * Complex.t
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

  let to_equation (Fact (lhs, rel)) : string Equation.t =
    let open Complex in
    let half = { re = 0.5; im = 0. } in
    match rel with
    | At pos -> ([ (lhs, one) ], Point.to_complex pos)
    | Add (a, d) -> ([ (lhs, one); (a, neg one) ], Point.to_complex d)
    | Mid (a, b) -> ([ (lhs, neg one); (a, half); (b, half) ], Complex.zero)
end

type t = Fact.t list

let parse = Iter.map Fact.of_string %> List.of_iter

let both inp =
  let equations = inp |> List.map Fact.to_equation in
  let index = Hashtbl.create 16 in
  let var_i k =
    Hashtbl.get_or_add index ~f:(fun _ -> Hashtbl.length index + 1) ~k
  in
  equations |> List.iter (Equation.vars %> List.iter (var_i %> ignore));

  let num_vars = Hashtbl.length index and num_eqns = List.length equations in
  let mat = Lacaml.C.Mat.make num_eqns num_vars Complex.zero in
  let rhs = Lacaml.C.Mat.make num_vars 1 Complex.zero in

  equations
  |> List.iteri (fun r (coeffs, const) ->
      (* 1-indexing :(( *)
      let r = r + 1 in
      rhs.{r, 1} <- const;
      coeffs |> List.iter (fun (v, coeff) -> mat.{r, var_i v} <- coeff));

  (* single-precision Complex GEneral matrix Least Squares *)
  Lacaml.C.gels mat rhs;

  fun needle ->
    let Complex.{ re = x; im = y } = rhs.{var_i needle, 1} in
    Printf.printf "%f,%f\n" x y;
    Printf.printf "%.0f,%.0f\n" x y

let part_1 inp = both inp "SHOVEL"
let part_2 inp = both inp "X"
