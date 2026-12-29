# self.nix

```sh
# Run all assertions
nix eval --json --file tests.nix

# Inspect Self delegation, std.resend (undirected resend), self.<p>- (directed resend), & ambiguity error
nix eval --file demo.nix example.alice.greeting
nix eval --file demo.nix example.alice.loud-.greeter-.greeting
nix eval --file demo.nix example.bob.greeting
nix eval --file demo.nix example.charlie.greeting
nix eval --file demo.nix example.ambiguous.greeting   # errors with ambiguity message!

# Inspect records == labels + partial override
nix eval --file demo.nix org.kotlinlang.ktfmt.package

# Inspect mounted `computer.helium`, its underlying `mount-` view, & its Mirror's `slots.own`
nix eval --file demo.nix computer.helium.package
nix eval --file demo.nix --apply 'd: (d.std.reflect d.computer.helium).slots.own'
```

# Credits

- Self
- Lattice subgrouping (Lots of tests and implementation were taken from the CUE
  repo!), I found out about Lattice subgrouping & CUE while working on the Cab
  theory. I find CUE by itself quite insufficient for a good Operating System,
  however.
- Haskell & all its typefuckery
- Nixpkgs lib & NixOS modules not being good enough
