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
    144 rows, 20 columns, 296 non-zeros
          0: obj =   0.000000000e+00 inf =   2.400e+01 (20)
         20: obj =   6.000000000e+00 inf =   4.000e+00 (4)
    LP HAS NO PRIMAL FEASIBLE SOLUTION
    making conn (0, 0) (0, 1)
    making conn (0, 0) (1, 0)
    making closed (0, 0) (0, 1)
    making closed (0, 0) (1, 0)
    making conn (0, 1) (0, 2)
    making conn (0, 1) (1, 1)
    making closed (0, 1) (0, 2)
    making conn (0, 2) (1, 2)
    making closed (0, 2) (1, 2)
    making conn (1, 0) (1, 1)
    making conn (1, 0) (2, 0)
    making closed (1, 0) (2, 0)
    making conn (1, 1) (1, 2)
    making conn (1, 1) (2, 1)
    making conn (1, 2) (2, 2)
    making closed (1, 2) (2, 2)
    making conn (2, 0) (2, 1)
    making closed (2, 0) (2, 1)
    making conn (2, 1) (2, 2)
    making closed (2, 1) (2, 2)
    LP relaxation is NoFeasible
    |}]
