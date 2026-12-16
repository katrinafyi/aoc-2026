  $ aoc-2026 -d 7 <<EOF
  > A is at 10606,13707
  > B is +17,-161 from A
  > C is -91,+60 from D
  > E is at 10379,13888
  > G is +0,-0 from H
  > SHOVEL is between F and C
  > F is at 9960,13817
  > D is between E and B
  > EOF
  running day 7, part 1 with /dev/stdin...
  m=16 n=18
  Fatal error: exception Invalid_argument("Lacaml.D.gels: m: valid=[0..1] got=18")
  [2]


  $ OCAMLRUNPARAM=b aoc-2026 -d 7 d7.txt
  running day 7, part 1 with d7.txt...
  m=1612 n=1790
  Fatal error: exception Invalid_argument("Lacaml.D.gels: m: valid=[0..1] got=1790")
  Raised at Stdlib.invalid_arg in file "stdlib.ml", line 30, characters 20-45
  Called from Lacaml__Utils.check_dim1_mat in file "src/utils.ml" (inlined), line 590, characters 2-70
  Called from Lacaml__Utils.gelsX_get_params in file "src/utils.ml", line 861, characters 2-47
  Called from Lacaml__Impl4_D.gels in file "src/impl4_D.ml", line 1487, characters 19-64
  Called from Aoc_2026__Day07.part_1 in file "lib/day07.ml", line 79, characters 2-23
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Stdlib__List.iter in file "list.ml", line 114, characters 12-15
  Called from Dune__exe__Main in file "bin/main.ml", line 1, characters 9-23
  [2]
