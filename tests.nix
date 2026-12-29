# Runs the entire in-system mirror-attached test suite across `std`, `example`, `org`, `be`, `computer`, and `tests/`!
let
  demo = import ./demo.nix;
in
(
  demo
  |> demo.std.fork {
    tests = demo.org.nixos.nix.Path.toVfs ./tests |> demo.std.Vfs.discover;
  }
).std.test.runAll'
