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
  corners:
  3
  4
  2
  7
  soln:
  6
  running day 6, part 2 with /dev/stdin...
  Fatal error: exception Not_found
  Raised at Stdlib__Hashtbl.find in file "hashtbl.ml", line 546, characters 17-32
  Called from Aoc_2026__Day06.ktree_of_adjmap.inner in file "lib/day06.ml", line 25, characters 4-24
  Called from Aoc_2026__Day06.ktree_of_adjmap in file "lib/day06.ml", line 28, characters 24-40
  Called from CCFun.compose in file "src/core/CCFun.pp.ml" (inlined), line 13, characters 31-36
  Called from Aoc_2026__Day06.triangulate in file "lib/day06.ml", line 36, characters 10-50
  Called from CCFun.compose in file "src/core/CCFun.pp.ml" (inlined), line 13, characters 31-36
  Called from Aoc_2026__Day06.triangulate in file "lib/day06.ml", line 36, characters 10-65
  Called from CCFun.compose in file "src/core/CCFun.pp.ml" (inlined), line 13, characters 31-36
  Called from Aoc_2026__Day06.triangulate in file "lib/day06.ml", lines 36-37, characters 9-27
  Called from Stdlib__List.map in file "list.ml", line 89, characters 15-19
  Called from Stdlib__List.map in file "list.ml", line 90, characters 14-21
  Called from Aoc_2026__Day06.triangulate in file "lib/day06.ml", lines 34-37, characters 4-27
  Called from Aoc_2026__Day06.part_2.(fun) in file "lib/day06.ml", lines 76-77, characters 8-35
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Dune__exe__Main in file "bin/main.ml", lines 49-50, characters 2-76
  [2]


  $ aoc-2026 -d 6 d6.txt
  running day 6, part 1 with d6.txt...
  corners:
  597
  772
  1224
  4
  soln:
  538
  running day 6, part 2 with d6.txt...
  [28; 19; 32; 22; 27; 30]
  ("2026", (41, 52))
