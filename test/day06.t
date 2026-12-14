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
  Fatal error: exception Failure("hd")
  Raised at Stdlib.failwith in file "stdlib.ml", line 29, characters 17-33
  Called from Stdlib__List.hd in file "list.ml" (inlined), line 32, characters 10-23
  Called from Aoc_2026__Day06.n_source_shortest_path in file "lib/day06.ml", line 36, characters 15-34
  Called from Aoc_2026__Day06.find_constrained_points in file "lib/day06.ml", lines 60-62, characters 2-27
  Called from Iter.iterate in file "src/Iter.ml", line 53, characters 12-17
  Called from Iter.find_map in file "src/Iter.ml", lines 739-744, characters 5-34
  Called from Aoc_2026__Day06.part_2 in file "lib/day06.ml", lines 87-91, characters 2-22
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
  (41, 52)
