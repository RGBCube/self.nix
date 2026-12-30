# self.nix

```sh
# Run all mirror-attached tests across the entire repo (explicitly local to `lobby`)
nix eval --json -f . --apply "lobby: lobby |> lobby.std.test.run'"

# Run tests on any single subtree (paths reported relative to that subtree)
nix eval --json -f . --apply "lobby: lobby.std.Value |> lobby.std.test.run'"

# Inspect Self delegation, std.resend (undirected resend), self.<p>- (directed resend), & ambiguity error
nix eval -f . example.alice.greeting
nix eval -f . example.alice.loud-.greeter-.greeting
nix eval -f . example.bob.greeting
nix eval -f . example.charlie.greeting
nix eval -f . example.ambiguous.greeting   # errors with ambiguity message!

# Inspect mini-ncc workspace (records == labels, partial overrides, CoW MOUNT, local buildsOf)
nix eval -f . example.ncc.workspace.org.kotlinlang.ktfmt.package
nix eval -f . example.ncc.workspace.computer.helium.package
nix eval -f . --apply "lobby: lobby.example.ncc.workspace.computer.helium |> lobby.std.debug.inspect" --json
```

# Credits

- Self
- Lattice subgrouping (Lots of tests and implementation were taken from the CUE
  repo!), I found out about Lattice subgrouping & CUE while working on the Cab
  theory. I find CUE by itself quite insufficient for a good Operating System,
  however.
- Haskell & all its typefuckery
- Nixpkgs lib & NixOS modules not being good enough
