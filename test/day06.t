  $ aoc-2026 -d 6 <<EOF
  > 7-8
  > 6-9,8
  > 1-4,6
  > 5-7,6,2
  > 9-2,4
  > 3-1
  > 8-3
  > EOF
  running day 6, part 1 with /dev/stdin...
  Fatal error: exception Invalid_argument("Button.of_string")
  Raised at Stdlib.invalid_arg in file "stdlib.ml", line 30, characters 20-45
  Called from Stdlib__List.map in file "list.ml", line 85, characters 15-19
  Called from Iter.flat_map_l.(fun) in file "src/Iter.ml", line 136, characters 60-65
  Called from Iter.MList.iter in file "src/Iter.ml", line 239, characters 8-15
  Called from CCList.of_iter in file "src/core/CCList.ml", line 1558, characters 2-27
  Called from Dune__exe__Main.run in file "bin/main.ml", line 37, characters 15-37
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Dune__exe__Main in file "bin/main.ml", lines 49-50, characters 2-76
  [2]
