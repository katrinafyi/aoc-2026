let usage = "aoc-2026 -d <day> -p <part>"

let days : (string * (module Aoc_2026.Sig.Day)) list =
  [
    ("1", (module Aoc_2026.Day01));
    ("2", (module Aoc_2026.Day02));
    ("3", (module Aoc_2026.Day03));
    ("4", (module Aoc_2026.Day04));
    ("5", (module Aoc_2026.Day05));
    ("6", (module Aoc_2026.Day06));
    ("7", (module Aoc_2026.Day07));
    ("8", (module Aoc_2026.Day08));
    ("9", (module Aoc_2026.Day09));
  ]

let day_chosen = ref []
let set_day_chosen x = day_chosen := !day_chosen @ [ x ]
let part_chosen = ref []
let set_part_chosen x = part_chosen := !part_chosen @ [ x ]

let speclist =
  Arg.align
    [
      ("-d", Arg.Symbol (List.map fst days, set_day_chosen), "Day to run");
      ("-p", Arg.Symbol ([ "1"; "2" ], set_part_chosen), "Part of day");
    ]

let input_files = ref []
let rest_fun filename = input_files := !input_files @ [ filename ]

let read_lines_of_filename =
  CCCache.with_cache (CCCache.unbounded ~eq:CCEqual.poly 1) (fun filename ->
      CCIO.with_in filename (fun in_ch ->
          CCIO.read_lines_iter in_ch |> Iter.persistent))

let run ~day ~part filename =
  Printf.printf "running day %s, part %s with %s...\n" day part filename;
  let (module Chosen_day) = List.assoc day days in
  let lines = read_lines_of_filename filename in
  let parsed = Chosen_day.parse lines in
  parsed
  |>
  match part with
  | "1" -> Chosen_day.part_1
  | "2" -> Chosen_day.part_2
  | _ -> invalid_arg "wrong part"

let main () =
  Arg.parse speclist rest_fun usage;
  if List.is_empty !input_files then input_files := [ "/dev/stdin" ];
  if List.is_empty !part_chosen then part_chosen := [ "1"; "2" ];
  Iter.product (Iter.of_list !day_chosen) (Iter.of_list !part_chosen)
  |> Iter.iter2 (fun day part -> !input_files |> List.iter (run ~day ~part))
