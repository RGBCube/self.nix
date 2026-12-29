# Runs the entire in-system mirror-attached test suite across `std`, `example`, `org`, `be`, `computer`, and `tests/`!
let
  demo = import ./demo.nix;
in
(demo |> demo.std.fork { tests = demo.std.Path.discover ./tests; }).std.test.runAll'
