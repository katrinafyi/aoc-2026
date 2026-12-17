  $ aoc-2026 -d 9 <<EOF
  > ...#..
  > ......
  > F...F.
  > L..7..
  > ......
  > ...#..
  > EOF
  GLPK Simplex Optimizer 5.0
  544 rows, 107 columns, 1440 non-zeros
        0: obj =   0.000000000e+00 inf =   2.200e+01 (22)
       23: obj =   7.500000000e+00 inf =   0.000e+00 (0)
  OPTIMAL LP SOLUTION FOUND
  GLPK Integer Optimizer 5.0
  544 rows, 107 columns, 1440 non-zeros
  107 integer variables, all of which are binary
  Integer optimization begins...
  Long-step dual simplex will be used
  +    23: mip =     not found yet >=              -inf        (1; 0)
  +    45: >>>>>   1.800000000e+01 >=   1.800000000e+01   0.0% (1; 0)
  +    45: mip =   1.800000000e+01 >=     tree is empty   0.0% (0; 1)
  INTEGER OPTIMAL SOLUTION FOUND
  running day 9, part 1 with /dev/stdin...
  F-7#F7
  L.....
  F..JF.
  L..7..
  F.....
  L-J#LJ
  running day 9, part 2 with /dev/stdin...
