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
  10184.999023,13797.000000
  10185,13797
  running day 7, part 2 with /dev/stdin...
  Fatal error: exception Invalid_argument("index out of bounds")
  [2]


  $ OCAMLRUNPARAM=b aoc-2026 -d 7 d7.txt
  running day 7, part 1 with d7.txt...
  14615.003906,12431.001953
  14615,12431
  running day 7, part 2 with d7.txt...
  13231.056641,15187.125977
  13231,15187
