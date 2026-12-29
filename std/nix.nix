{ std, ... }:
{
  org.nixos.nix =
    std.doc ''
      Host Nix VM interop objects (`Null`, `Derivation`, `String.{Pure,Contextual,Context}`), quarantined out of platform-agnostic `std`.
    ''
    <| std.object (
      { self, std, ... }:
      std.test.suite {
        nullFits = null |> std.test.fits self.Null;
        nullNotInt = null |> std.test.notFits std.Int;
        nullToOptionNull = (null |> self.Null.toOption) |> std.test.eq std.Option.None;
        nullToOptionValue = (42 |> self.Null.toOption) |> std.test.eq (std.Option.Some 42);
        nullFromOptionNone = (std.Option.None |> self.Null.fromOption) |> std.test.eq null;
        nullFromOptionSome = (std.Option.Some 42 |> self.Null.fromOption) |> std.test.eq 42;

        derivationFits =
          {
            type = "derivation";
            name = "fake";
          }
          |> std.test.fits self.Derivation;
        nonDerivationRejected = { type = "other"; } |> std.test.notFits self.Derivation;

        pureStringFits = "hello" |> std.test.fits self.String.Pure;
        pureStringNotContextual = "hello" |> std.test.notFits self.String.Contextual;
        pureFitsString = self.String.Pure |> std.test.fits std.String;
        contextualFitsString = self.String.Contextual |> std.test.fits std.String;
        contextSchemaAccepts =
          {
            "/nix/store/00000000000000000000000000000000-foo.drv" = {
              outputs = [ "out" ];
            };
          }
          |> std.test.fits self.String.Context;
        contextSchemaRejectsBad =
          {
            "/nix/store/00000000000000000000000000000000-foo.drv" = {
              outputs = [ 123 ];
            };
          }
          |> std.test.notFits self.String.Context;
        emptyContext = ("hello" |> self.String.getContext) |> std.test.eq { };
        discardContextPreservesText = ("hello" |> self.String.discardContext) |> std.test.eq "hello";
      }
      <| {
        Null =
          std.doc "Nix `null` value schema and `Option` conversion (`toOption`, `fromOption`)."
          <| std.object ({ ... }: { });

        Derivation =
          std.doc "Nix derivation lattice schema (implicitly treated as a Self boundary)."
          <| std.object ({ ... }: { });

        String =
          std.doc ''
            Nix string context types (`Pure`, `Contextual`, `Context`) and context operations (`hasContext`, `getContext`, `copyContextFrom`, `discardContext`, `appendContext`).
          ''
          <| std.object ({ ... }: { });
      }
    );
}
