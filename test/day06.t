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
  6
  running day 6, part 2 with /dev/stdin...
  Fatal error: exception Invalid_argument("option is None")
  Raised at Stdlib.invalid_arg in file "stdlib.ml", line 30, characters 20-45
  Called from Stdlib__Option.get in file "option.ml" (inlined), line 21, characters 41-69
  Called from Aoc_2026__Day06.part_2 in file "lib/day06.ml", lines 63-64, characters 4-17
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Dune__exe__Main in file "bin/main.ml", lines 49-50, characters 2-76
  [2]


  $ aoc-2026 -d 6 d6.txt
  running day 6, part 1 with d6.txt...
  538
  running day 6, part 2 with d6.txt...
  [28; 19; 32]
  (29, 40)
  (30, 41)
  (31, 42)
  (32, 43)
  (33, 44)
  (34, 45)
  (35, 46)
  (36, 47)
  (37, 48)
  (38, 49)
  (39, 50)
  (40, 51)
  (41, 52)
  (42, 53)
  (43, 54)
  (44, 55)
  (45, 56)
  (46, 57)
  (47, 58)
