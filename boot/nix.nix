{ ... }:
{
  # Stage-0 implicit atom registration for host Nix derivations (frozen at Stage 1).
  std.atom.implicit.derivation =
    attrs: builtins.isAttrs attrs && (attrs ? type) && attrs.type == "derivation";
}
