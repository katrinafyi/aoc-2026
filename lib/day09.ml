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
    %> fun pcb ->
    let blocked =
      Iter.append
        (Iter.int_range ~start:0 ~stop:(pcb.rows - 1)
        |> Iter.flat_map_l (fun r -> [ (r, -1); (r, pcb.cols) ]))
        (Iter.int_range ~start:0 ~stop:(pcb.cols - 1)
        |> Iter.flat_map_l (fun c -> [ (-1, c); (pcb.rows, c) ]))
      |> Iter.fold (Fun.flip PointSet.add) pcb.blocked
    in
    { pcb with blocked }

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

  let add_clingo_fact pcb s =
    let s = String.replace ~sub:"m" ~by:"-" s in
    String.split_on_char '_' s |> List.filter_map int_of_string_opt |> function
    | [ r1; c1; r2; c2 ] -> set_conn pcb (r1, c1) (r2, c2)
    | _ -> invalid_arg ""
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

let print_manufacturing_cost pcb =
  Pcb.iter_coords pcb
  |> Iter.filter_map (fun (r, c) ->
      Pcb.char_at pcb (r, c)
      |> Option.map base_print_time
      |> Option.map (( * ) (1 + r + (1000 * c))))
  |> Iter.sum |> Printf.printf "%d\n"

let sanitise =
  String.map (function
    | c when Char.is_digit_ascii c || Char.is_letter_ascii c -> c
    | '-' -> 'm'
    | _ -> '_')

let make_name prefix p1 p2 =
  let p p = "p_" ^ sanitise (Point.show p) in
  let p1, p2 = (p p1, p p2) in
  let p1, p2 = if String.compare p1 p2 < 0 then (p1, p2) else (p2, p1) in
  Printf.sprintf "%s(%s,%s)" prefix p1 p2

let make_name_d prefix p1 d = make_name prefix p1 (Point.dir_move d p1)

let part_1 pcb =
  let get_conn = make_name_d "conn" and get_closed = make_name_d "-conn" in

  let cnstr =
    Iter.product (Pcb.iter_coords pcb) (List.to_iter Point.dirs)
    |> Iter.filter (fst %> Pcb.blocked pcb %> not)
    |> Iter.flat_map_l (fun (pos, d) ->
        let others f =
          List.remove_one ~eq:Stdlib.( = ) d Point.dirs
          |> List.to_string ~sep:" ; " (f pos)
        in

        let conn = get_conn pos d and closed = get_closed pos d in
        [
          (* not both conn and closed *)
          "";
          (* at most two connections per position *)
          Printf.sprintf "{ %s ; %s } 2." conn (others get_conn);
          (* if at least two other edges are closed, we must be connected *)
          Printf.sprintf "%s :- 2 { %s }." conn (others get_closed);
          (* if at least two other edges are connected, we must be closed *)
          Printf.sprintf "%s :- 2 { %s }." closed (others get_conn);
        ])
    |> Iter.to_list
  in

  let constants =
    Iter.product (PointSet.to_iter pcb.blocked) (List.to_iter Point.dirs)
    |> Iter.map (fun (pos, d) -> Printf.sprintf "%s." (get_closed pos d))
  in

  let connected =
    Hashtbl.keys pcb.conns
    |> Iter.map (fun (p1, p2) -> Printf.sprintf "%s." (make_name "conn" p1 p2))
  in

  (* Pcb.pp_board Format.stdout pcb; *)
  CCIO.with_out "d9.lp" (fun out ->
      CCIO.write_lines_l out cnstr;
      CCIO.write_lines_iter out constants;
      CCIO.write_lines_iter out connected;
      output_string out "\n#show conn/2.\n")

let part_2 pcb =
  "conn(p__5__7_,p__6__7_) conn(p__5__4_,p__5__5_) conn(p__4__8_,p__4__9_) \
   conn(p__3__5_,p__3__6_) conn(p__2__3_,p__3__3_) conn(p__8__3_,p__9__3_) \
   conn(p__3__5_,p__4__5_) conn(p__6__4_,p__6__5_) conn(p__2__2_,p__3__2_) \
   conn(p__2__6_,p__2__7_) conn(p__4__9_,p__5__9_) conn(p__6__7_,p__7__7_) \
   conn(p__4__0_,p__4__1_) conn(p__3__6_,p__3__7_) conn(p__3__3_,p__3__4_) \
   conn(p__8__6_,p__8__7_) conn(p__3__0_,p__4__0_) conn(p__5__9_,p__6__9_) \
   conn(p__1__3_,p__1__4_) conn(p__0__1_,p__1__1_) conn(p__8__8_,p__8__9_) \
   conn(p__5__4_,p__6__4_) conn(p__8__2_,p__9__2_) conn(p__7__3_,p__8__3_) \
   conn(p__1__3_,p__2__3_) conn(p__5__5_,p__5__6_) conn(p__7__2_,p__8__2_) \
   conn(p__7__0_,p__8__0_) conn(p__6__0_,p__7__0_) conn(p__6__1_,p__6__2_) \
   conn(p__1__2_,p__2__2_) conn(p__2__9_,p__3__9_) conn(p__1__6_,p__2__6_) \
   conn(p__3__8_,p__3__9_) conn(p__8__5_,p__8__6_) conn(p__4__7_,p__4__8_) \
   conn(p__8__7_,p__8__8_) conn(p__6__2_,p__7__2_) conn(p__2__7_,p__2__8_) \
   conn(p__0__6_,p__1__6_) conn(p__1__1_,p__2__1_) conn(p__8__9_,p__9__9_) \
   conn(p__0__9_,p__1__9_) conn(p__0__8_,p__0__9_) conn(p__9__8_,p__9__9_) \
   conn(p__9__7_,p__9__8_) conn(p__5__8_,p__6__8_) conn(p__5__7_,p__5__8_) \
   conn(p__1__7_,p__1__8_) conn(p__9__6_,p__9__7_) conn(p__0__7_,p__1__7_) \
   conn(p__9__5_,p__9__6_) conn(p__4__5_,p__4__6_) conn(p__1__5_,p__2__5_) \
   conn(p__2__4_,p__2__5_) conn(p__7__3_,p__7__4_) conn(p__5__2_,p__5__3_) \
   conn(p__0__2_,p__1__2_) conn(p__0__2_,p__0__3_) conn(p__4__2_,p__4__3_) \
   conn(p__9__0_,p__9__1_) conn(p__6__1_,p__7__1_) conn(p__7__1_,p__8__1_) \
   conn(p__5__0_,p__5__1_) conn(p__0__0_,p__0__1_) conn(p__8__0_,p__9__0_) \
   conn(p__5__0_,p__6__0_) conn(p__0__0_,p__1__0_) conn(p__1__0_,p__2__0_) \
   conn(p__4__3_,p__5__3_) conn(p__0__3_,p__0__4_) conn(p__2__4_,p__3__4_) \
   conn(p__8__1_,p__9__1_) conn(p__9__2_,p__9__3_) conn(p__9__4_,p__9__5_) \
   conn(p__8__4_,p__9__4_) conn(p__7__8_,p__7__9_) conn(p__6__9_,p__7__9_) \
   conn(p__6__8_,p__7__8_) conn(p__7__6_,p__7__7_)" |> String.split_on_char ' '
  |> List.iter (Pcb.add_clingo_fact pcb);

  Pcb.pp_board Format.stdout pcb;

  print_manufacturing_cost pcb
