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
  Raised at Iter.find_pred_exn in file "src/Iter.ml", line 778, characters 12-27
  Called from Aoc_2026__Day06.extend_known_points in file "lib/day06.ml", lines 62-64, characters 4-73
  Called from Iter.iterate in file "src/Iter.ml", line 53, characters 12-17
  Called from Iter.find_map in file "src/Iter.ml", lines 739-744, characters 5-34
  Called from Aoc_2026__Day06.part_2 in file "lib/day06.ml", lines 88-92, characters 2-46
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
