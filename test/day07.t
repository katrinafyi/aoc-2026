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
  Fatal error: exception Invalid_argument("index out of bounds")
  [2]


  $ OCAMLRUNPARAM=b aoc-2026 -d 7 d7.txt
  running day 7, part 1 with d7.txt...
  m=1612 n=1790
  13231.0,15187.0
  running day 7, part 2 with d7.txt...
