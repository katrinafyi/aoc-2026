open Containers

let%expect_test "basic" =
  let lines = {|
...
.#.
...
|} |> String.trim |> String.lines_iter in
  let parsed = lines |> Aoc_2026.Day09.parse in

  Aoc_2026.Day09.part_1 parsed;
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  (* CR expect_test_collector: This test expectation appears to contain a backtrace.
     This is strongly discouraged as backtraces are fragile.
     Please change this test to not include a backtrace. *)
  (Invalid_argument "LP relaxation is NoFeasible")
  Raised at Stdlib.invalid_arg in file "stdlib.ml", line 30, characters 20-45
  Called from Stdlib__Result.get_ok' in file "result.ml" (inlined), line 22, characters 46-59
  Called from Aoc_2026__Day09.part_1 in file "lib/day09.ml", line 137, characters 17-56
  Called from Test_aoc_2026__Day09.(fun) in file "test/day09.ml", line 11, characters 2-30
  Called from Ppx_expect_runtime__Test_block.Configured.dump_backtrace in file "runtime/test_block.ml", line 142, characters 10-28

  Trailing output
  ---------------
  GLPK Simplex Optimizer 5.0
  108 rows, 20 columns, 208 non-zeros
        0: obj =   0.000000000e+00 inf =   2.400e+01 (20)
       15: obj =   7.000000000e+00 inf =   2.000e+00 (1)
  LP HAS NO PRIMAL FEASIBLE SOLUTION
  |}]
