# Stage-0 `std` primitives assembled from Stage-0 `{ std }`.
# Pure mechanics only — documentation, traits, and tests are layered in `std/self.nix`.
{ std }:
{
  inherit (std)
    kernel
    callable
    throwIf
    ;
  inherit (std.kernel.expr)
    object
    module
    resend
    metadata
    ;
  inherit (std.kernel)
    isObject
    isAtom
    mirrorOf
    mirrorOf'
    evaluate
    ;

  atom = std.callable std.kernel.expr.atom // {
    implicit = std.kernel.expr.atom std.kernel.implicitAtoms;
  };

  document =
    text:
    std.kernel.expr.metadata {
      org.markdown.documentation = text |> std.String.stripEnd "\n" |> std.Option.unwrapOr text;
    };

  metadataOf = value: value |> std.kernel.mirrorOf |> std.Option.map ({ metadata, ... }: metadata);

  metadataOf' =
    value:
    value
    |> std.kernel.mirrorOf
    |> std.Option.map ({ metadata, ... }: metadata)
    |> std.Option.expect' "std.metadataOf': expected an object";

  when = cond: content: cond |> std.Bool.branch content std.kernel.expr.empty;
}
