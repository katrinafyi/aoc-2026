open Containers

let%expect_test "basic" =
  let lines = {|
...
.#.
...
|} |> String.trim |> String.lines_iter in
  let parsed = lines |> Aoc_2026.Day09.parse in

  Aoc_2026.Day09.part_1 parsed;
  [%expect
    {|
    GLPK Simplex Optimizer 5.0
    128 rows, 20 columns, 260 non-zeros
          0: obj =   0.000000000e+00 inf =   1.600e+01 (16)
          8: obj =   4.000000000e+00 inf =   0.000e+00 (0)
    OPTIMAL LP SOLUTION FOUND
    GLPK Integer Optimizer 5.0
    128 rows, 20 columns, 260 non-zeros
    20 integer variables, all of which are binary
    Integer optimization begins...
    Long-step dual simplex will be used
    +     8: mip =     not found yet >=              -inf        (1; 0)
    +    16: >>>>>   8.000000000e+00 >=   8.000000000e+00   0.0% (1; 0)
    +    16: mip =   8.000000000e+00 >=     tree is empty   0.0% (0; 1)
    INTEGER OPTIMAL SOLUTION FOUND
    F-7
    |#|
    L-J
    50104
    |}]

let%expect_test "example1" =
  let lines = {|
...
...
|} |> String.trim |> String.lines_iter in
  let parsed = lines |> Aoc_2026.Day09.parse in

  Aoc_2026.Day09.part_1 parsed;
  [%expect
    {|
    GLPK Simplex Optimizer 5.0
    96 rows, 10 columns, 124 non-zeros
          0: obj =   0.000000000e+00 inf =   3.000e+00 (3)
          5: obj =   1.000000000e+00 inf =   0.000e+00 (0)
    OPTIMAL LP SOLUTION FOUND
    GLPK Integer Optimizer 5.0
    96 rows, 10 columns, 124 non-zeros
    10 integer variables, all of which are binary
    Integer optimization begins...
    Long-step dual simplex will be used
    +     5: mip =     not found yet >=              -inf        (1; 0)
    +     8: >>>>>   2.000000000e+00 >=   2.000000000e+00   0.0% (1; 0)
    +     8: mip =   2.000000000e+00 >=     tree is empty   0.0% (0; 1)
    INTEGER OPTIMAL SOLUTION FOUND
    F-7
    L-J
    46069
    |}]
