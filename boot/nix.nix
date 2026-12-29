{ std, org, ... }:
{
  org.nixos.nix = {
    Null = {
      value- = std.Value.Basic "org.nixos.nix.Null";

      toOption = value: value |> std.cmp.ne null |> std.Bool.thenSome value;

      fromOption = std.Option.match {
        Some = std.Function.id;
        None = std.Function.const null;
      };
    };

    Derivation = {
      value- = std.Value.Refine "org.nixos.nix.Derivation" org.nixos.nix.Derivation.is std.Any;

      is =
        attrs:
        builtins.isAttrs attrs && (attrs |> std.Attrs.get "type" |> std.Option.any (std.cmp.eq "derivation"));
    };

    String = {
      value- = std.Value.Basic "std.String";

      Pure = std.String |> std.Value.Refine "org.nixos.nix.String.Pure" (s: !builtins.hasContext s);

      Contextual = std.String |> std.Value.Refine "org.nixos.nix.String.Contextual" builtins.hasContext;

      Context = std.Attrs (
        std.Value.Record {
          optional = {
            path = std.Bool;
            allOutputs = std.Bool;
            outputs = std.List std.String;
          };
        }
      );

      hasContext = builtins.hasContext;
      getContext = builtins.getContext;
      copyContextFrom = src: s: builtins.substring 0 0 src + s;
      discardContext = builtins.unsafeDiscardStringContext;
      appendContext = ctx: s: builtins.appendContext s ctx;
    };
  };

  std.boundary.implicit.derivation = org.nixos.nix.Derivation.is;
}
