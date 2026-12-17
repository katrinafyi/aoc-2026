open Containers
open Fun.Infix
open Lib

module Pcb = struct
  type t = {
    rows : int; [@default 0]
    cols : int; [@default 0]
    blocked : PointSet.t; [@default PointSet.empty] [@opaque]
    conns : (Point.t * Point.t, unit) Hashtbl.t; [@default Hashtbl.create 16]
  }
  [@@deriving show, make]

  let in_bounds { rows; cols } (r, c) = 0 <= r && r < rows && 0 <= c && c < cols
  let set_conn pcb a b = Hashtbl.replace pcb.conns (a, b) ()

  let get_conn pcb a b =
    List.exists (Hashtbl.mem pcb.conns) [ (a, b); (b, a) ]
    && in_bounds pcb a && in_bounds pcb b

  let blocked pcb a = PointSet.mem a pcb.blocked
  let blocked2 pcb a b = List.exists (blocked pcb) [ a; b ]

  let char_assoc : (char * Point.dir list) list =
    [
      ('F', [ Right; Down ]);
      ('L', [ Up; Right ]);
      ('7', [ Down; Left ]);
      ('J', [ Up; Left ]);
      ('|', [ Up; Down ]);
      ('-', [ Right; Left ]);
    ]

  let of_string =
    Iter.zip_i
    %> Iter.flat_map (fun (r, row) ->
        Iter.of_str row |> Iter.mapi (fun c -> Pair.make (r, c)))
    %> Iter.fold
         (fun pcb (((r, c) as pos), char) ->
           let rows = max pcb.rows (r + 1) and cols = max pcb.cols (c + 1) in
           let pcb = { pcb with rows; cols } in
           match char with
           | '#' -> { pcb with blocked = PointSet.add pos pcb.blocked }
           | '.' -> pcb
           | char ->
               List.to_iter (List.assoc ~eq:Char.equal char char_assoc)
               |> Iter.map (fun d -> (pos, Point.dir_move d pos))
               |> Iter.iter2 (set_conn pcb);
               pcb)
         (make ())

  let iter_coords { rows; cols } =
    Iter.product
      (Iter.int_range ~start:0 ~stop:(rows - 1))
      (Iter.int_range ~start:0 ~stop:(cols - 1))

  let char_at =
    let char_assoc_rev = List.map Pair.swap char_assoc in
    fun pcb pos ->
      let get d = get_conn pcb pos (Point.dir_move d pos) in
      let asd = List.filter get Point.dirs in
      (* Printf.printf " %s len %d\n" (Point.show pos) (List.length asd); *)
      (* List.iter (Point.show_dir %> print_endline) asd; *)
      List.assoc_opt ~eq:Stdlib.( = ) asd char_assoc_rev

  let pp_board fmt pcb =
    iter_coords pcb
    |> Iter.flat_map_l (fun pos ->
        (char_at pcb pos
        |> Option.get_or ~default:(if blocked pcb pos then '#' else '.'))
        :: (if snd pos = pcb.cols - 1 then [ '\n' ] else []))
    |> Iter.iter (Format.pp_print_char fmt);
    Format.pp_print_flush fmt ()
end

type t = Pcb.t

let parse = Pcb.of_string

let base_print_time = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

(** assumes relation is symmetric *)
let make_vars prefix if_const =
  let tbl = Hashtbl.create 16 in

  ( tbl,
    fun a dir ->
      let b = Point.dir_move dir a in
      let a, b = if Stdlib.compare a b < 0 then (a, b) else (b, a) in
      match if_const a b with
      | Some x -> if x then Lp.Poly.one else Lp.Poly.zero
      | None ->
          Hashtbl.get_or_add tbl
            ~f:(fun (a, b) ->
              (* Printf.printf "making %s %s %s\n" prefix (Point.show a) *)
              (*   (Point.show b); *)
              let name = prefix ^ string_of_int (Hashtbl.length tbl) in
              Lp.Poly.var ~integer:true ~lb:0. ~ub:1. name)
            ~k:(a, b) )

let part_1 pcb =
  let in_bounds2 a b = Pcb.in_bounds pcb a && Pcb.in_bounds pcb b in
  let conn_tbl, get_conn =
    make_vars "conn" (fun a b ->
        match (in_bounds2 a b, Pcb.get_conn pcb a b) with
        | false, _ -> Some false
        | _, true -> Some true
        | _ -> None)
  in
  let closed_tbl, get_closed =
    make_vars "closed" (fun a b ->
        match (in_bounds2 a b, Pcb.blocked2 pcb a b) with
        | false, _ | _, true -> Some true
        | _ -> None)
  in

  let cnstr =
    Iter.product (Pcb.iter_coords pcb) (List.to_iter Point.dirs)
    |> Iter.filter (fst %> Pcb.blocked pcb %> not)
    |> Iter.flat_map_l (fun (pos, d) ->
        let sum_other f =
          List.remove_one ~eq:Stdlib.( = ) d Point.dirs
          |> List.map (f pos)
          |> List.fold_left Lp.Poly.( ++ ) Lp.Poly.zero
        in
        let conn = get_conn pos d and closed = get_closed pos d in

        let open Lp.Poly in
        let open Lp.Cnstr in
        let two = one ++ one in
        let ( >=~ ) a b = a ++ one >~ b in
        let ( <=~ ) a b = b >=~ a in
        [
          (* not both conn and closed *)
          conn ++ closed <~ two;
          (* at most two connections per position *)
          conn ++ sum_other get_conn <=~ two;
          (* if at least two other edges are closed, we must be connected *)
          two *~ conn >=~ sum_other get_closed;
          (* if at least two other edges are connected, we must be closed *)
          two *~ closed >=~ sum_other get_conn;
        ])
    |> Iter.to_list
  in
  let objective =
    Lp.Objective.minimize (Hashtbl.values_list conn_tbl |> Lp.Poly.concat_list)
  in
  let problem = Lp.Problem.make objective cnstr in
  let solution = Lp_glpk.solve problem |> Result.get_ok' |> snd in

  Iter.product (Pcb.iter_coords pcb) (List.to_iter Point.dirs)
  |> Iter.iter2 (fun pos d ->
      if in_bounds2 pos (Point.dir_move d pos) then begin
        let x = Lp.compute_poly solution (get_conn pos d) in
        (* let y = Lp.compute_poly solution (get_closed pos d) in *)
        (* Printf.printf "%s %5s : conn=%.0f clos=%.0f\n" (Point.show pos) *)
        (*   (Point.show_dir d) x y; *)
        if x >. 0.5 then Pcb.set_conn pcb pos (Point.dir_move d pos)
      end);

  Pcb.pp_board Format.stdout pcb;

  (* Pcb.pp Format.stdout pcb; *)
  Pcb.iter_coords pcb
  |> Iter.filter_map (fun (r, c) ->
      Pcb.char_at pcb (r, c)
      |> Option.map base_print_time
      |> Option.map (( * ) (1 + r + (1000 * c))))
  |> Iter.sum |> Printf.printf "%d\n"

let part_2 inp = ()
