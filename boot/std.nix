# Stage-0 `std` primitives assembled from `boot/prelude.nix` and `boot/kernel.nix`.
# Pure mechanics only — documentation, traits, and tests are layered in `std/self.nix`.
prelude: kernel:
let
  resend = fn: kernel.expression "resend" { inherit fn; };

  atom = prelude.callable (value: kernel.expression "atom" { inherit value; }) // {
    implicit = kernel.expression "atom" { value = kernel.implicitAtoms; };
  };

  metadata = metadata: value: kernel.expression "metadata" { inherit metadata value; };

  document =
    text:
    metadata {
      org.markdown.documentation = text |> prelude.String.stripEnd "\n" |> prelude.Option.unwrapOr text;
    };

  metadataOf = value: (kernel.mirrorOf value).metadata;

  keysOf =
    value:
    if kernel.isObject value then (kernel.mirrorOf value).slots.all else value |> prelude.Attrs.keys;

  when = cond: content: if cond then content else kernel.empty;
in
{
  inherit
    kernel
    resend
    atom
    metadata
    document
    metadataOf
    keysOf
    when
    ;
  inherit (prelude) callable;
  inherit (kernel)
    object
    isObject
    isAtom
    mirrorOf
    throwIf
    evaluate
    ;
}
