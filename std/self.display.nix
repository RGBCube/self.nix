{ std, org }:
{
  Displayable =
    std.document ''
      Human-facing string formatting trait (`display`).
    ''
    <| std.define (
      self:
      std.test.spec (
        std.define (self: {
          spec- = std.test.Spec;

          cases.std.Displayable = {
            conforms = self.target |> std.test.implements std.Displayable;
            returnsString =
              self.values
              |> std.test.forAll "std.Displayable.returnsString" (
                value: value |> self.target.display |> std.Value.lte std.String
              );
          };
        })
      )
      <| {
        display = std.Value.abstract std.Function;
      }
    );

  Describable =
    std.document ''
      Developer-facing representation formatting trait (`describe`).
    ''
    <| std.define (
      self:
      std.test.spec (
        std.define (self: {
          spec- = std.test.Spec;

          cases.std.Describable = {
            conforms = self.target |> std.test.implements std.Describable;
            returnsString =
              self.values
              |> std.test.forAll "std.Describable.returnsString" (
                value: value |> self.target.describe |> std.Value.lte std.String
              );
          };
        })
      )
      <| {
        describe = std.Value.abstract std.Function;
      }
    );

  display =
    std.document ''
      Formats a custom displayable instance (`{ display : String; ... }`) or a displayable primitive (`std.String`, `std.Integer`, `std.Float`, `std.Bool`, `org.nixos.nix.Path`) as a human-facing `std.String`.
    ''
    <| std.test.suite {
      customInstance =
        std.object {
          name = "alice";
          display = "Alice";
        }
        |> std.display
        |> std.test.eq "Alice";
      string = "hi" |> std.display |> std.test.eq "hi";
      integer = 42 |> std.display |> std.test.eq "42";
      float = 1.5 |> std.display |> std.test.eq (1.5 |> std.Float.display);
      bool = true |> std.display |> std.test.eq "true";
      rejectsDictionary = std.test.throws (std.Integer |> std.display);
      rejectsFunction = std.test.throws ((value: value) |> std.display);
      rejectsAttrs = std.test.throws ({ a = 1; } |> std.display);
    }
    <| (
      value:
      [
        {
          when = std.Value.isLattice value;
          value = throw "std.display: value ${value |> std.describe} is not displayable";
        }
        {
          when = value |> std.Value.lte ({ display = std.String; } |> std.Value.open);
          value = value.display;
        }
        {
          when = value |> std.Value.lte std.String;
          value = value |> std.String.display;
        }
        {
          when = value |> std.Value.lte std.Integer;
          value = value |> std.Integer.display;
        }
        {
          when = value |> std.Value.lte std.Float;
          value = value |> std.Float.display;
        }
        {
          when = value |> std.Value.lte std.Bool;
          value = value |> std.Bool.display;
        }
        {
          when = value |> std.Value.lte org.nixos.nix.Path;
          value = value |> org.nixos.nix.Path.display;
        }
      ]
      |> std.Bool.cond (throw "std.display: value ${value |> std.describe} is not displayable")
    );

  describe =
    std.document ''
      Formats any Nix value or Self object into a developer-facing string with slot provenance annotations (`inherited from`, `resent from`, `overrides`), stripping `__metadata` and `parent-` views, catching throwing slots, and capping recursion at depth 4; call `std.describe.withDepth <depth>` to override.
    ''
    <| std.define (
      describeSelf:
      std.test.suite {
        annotatesProvenance =
          (std.object (
            std.define (root: {
              base = {
                inherited = 1;
                overridden = 10;
                resent = 100;
              };
              child = {
                base- = root.base;
                own = 2;
                overridden = 20;
                resent = std.resend (prev: prev + 5);
                fn = value: value + 1;
                broken = throw "boom";
              };
            })
          )).child
          |> describeSelf
          |> std.test.eq "{ broken = <error>; fn = <function>; inherited (inherited from $.base) = 1; overridden (overrides $.base) = 20; own = 2; resent (resent from $.base) = 105; }";

        showsAmbiguousParents =
          (std.object (
            std.define (root: {
              first = {
                value = 1;
              };
              second = {
                value = 2;
              };
              ambiguous = {
                first- = root.first;
                second- = root.second;
              };
            })
          )).ambiguous
          |> describeSelf
          |> std.test.eq "{ value (inherited from $.first, $.second) = <error>; }";

        fallsBackToParentSlotNameForLocalRoot =
          std.object {
            base- = std.object {
              inherited = 1;
            };
            own = 2;
          }
          |> describeSelf
          |> std.test.eq "{ inherited (inherited from $.base-) = 1; own = 2; }";

        truncatesWithHint =
          {
            level1 = {
              level2 = {
                leaf = 1;
              };
            };
          }
          |> describeSelf.withDepth 1
          |> std.test.eq "{ level1 = <depth 1 reached; override with std.describe.withDepth <depth>>; }";

        handlesCoinductiveObject =
          let
            described = std.Integer.Sum |> describeSelf.withDepth 2;
          in
          (described |> std.String.contains "empty (overrides $.std.Reducible) = 0")
          && (
            described
            |> std.String.contains "Dual (inherited from $.std.Reducible) = { Dual (inherited from $.reducible-) = <depth 2 reached; override with std.describe.withDepth <depth>>"
          )
          |> std.test.ok;

        handlesAbstractPrototypes =
          (std.Filesystem.File |> describeSelf |> std.String.contains "readTrimmed = <error>")
          && (
            std.Optic
            |> describeSelf.withDepth 2
            |> std.String.contains "invert (inherited from $.std.Optic.prototype-) = <error>"
          )
          |> std.test.ok;

        negativeDepthThrows = std.test.throws ({ a = 1; } |> describeSelf.withDepth (-1));

        customInstance =
          std.object {
            name = "alice";
            describe = "User(alice)";
          }
          |> describeSelf
          |> std.test.eq "User(alice)";

        formatsStructuredValues =
          {
            bound = std.Value.Bound.gt 0;
            callable = std.callable (value: value);
            drv = {
              type = "derivation";
              name = "hello-1.0";
            };
            emptyAttrs = { };
            emptyList = [ ];
            list = [
              1
              "hi"
            ];
            structured =
              {
                alpha,
                beta ? 1,
              }:
              alpha + beta;
          }
          |> describeSelf.withDepth 2
          |> std.test.eq "{ bound = >0; callable = <function>; drv = <derivation hello-1.0>; emptyAttrs = { }; emptyList = [ ]; list = [ 1, \"hi\" ]; structured = <function { alpha, beta? }>; }";
      }
      <|
        std.callable (describeSelf.withDepth 4)
        // {
          withDepth =
            std.document
              "Formats any Nix value or Self object into a developer-facing string up to `maxDepth` (`value |> std.describe.withDepth maxDepth`)."
              (
                let
                  formatSources = sources: sources |> std.List.map std.Path.display |> std.String.join ", ";

                  annotateKey =
                    slot: key:
                    std.Option.anyOf [
                      (
                        slot ? inherited && !std.List.isEmpty slot.inherited
                        |> std.Bool.thenSome "${key} (inherited from ${formatSources slot.inherited})"
                      )
                      (
                        slot ? resent && !std.List.isEmpty slot.resent
                        |> std.Bool.thenSome "${key} (resent from ${formatSources slot.resent})"
                      )
                      (
                        slot ? overrides && !std.List.isEmpty slot.overrides
                        |> std.Bool.thenSome "${key} (overrides ${formatSources slot.overrides})"
                      )
                    ]
                    |> std.Option.unwrapOr key;

                  formatEntries =
                    entries: "{ ${entries |> std.List.map (std.String.append ";") |> std.String.join " "} }";

                  describeAt =
                    maxDepth: remaining: value:
                    let
                      truncated = "<depth ${std.Integer.display maxDepth} reached; override with std.describe.withDepth <depth>>";
                    in
                    value
                    |> org.nixos.nix.eval.try
                    |> std.Option.mapOr "<error>" (
                      raw:
                      raw
                      |> std.metadata.of
                      |>
                        std.Option.mapOr
                          (
                            std.Option.anyOf [
                              (std.Value.isLattice raw |> std.Bool.thenSome (std.Value.describe raw))
                              (
                                raw
                                |> std.Value.lte org.nixos.nix.Derivation
                                |> std.Bool.thenSome "<derivation ${raw.name or "unnamed"}>"
                              )
                              (std.callable.isWrapper raw |> std.Bool.thenSome (std.Function.describe raw))
                              (
                                (raw |> std.Value.lte std.Attrs) || std.atom.implicit.tag raw
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (std.Attrs.isEmpty raw |> std.Bool.thenSome "{ }")
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr (
                                    raw
                                    |> std.Attrs.entries
                                    |> std.List.map (
                                      { name, value }: "${name} = ${describeAt maxDepth (remaining |> std.Integer.sub 1) value}"
                                    )
                                    |> formatEntries
                                  )
                                )
                              )
                              (raw |> std.Value.lte std.Function |> std.Bool.thenSome (std.Function.describe raw))
                              (
                                raw
                                |> std.Value.lte std.List
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (std.List.isEmpty raw |> std.Bool.thenSome "[ ]")
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr "[ ${
                                    raw
                                    |> std.List.map (item: describeAt maxDepth (remaining |> std.Integer.sub 1) item)
                                    |> std.String.join ", "
                                  } ]"
                                )
                              )
                              (raw |> std.Value.lte std.String |> std.Bool.thenSome (std.String.describe raw))
                              (raw |> std.Value.lte std.Integer |> std.Bool.thenSome (std.Integer.describe raw))
                              (raw |> std.Value.lte std.Float |> std.Bool.thenSome (std.Float.describe raw))
                              (raw |> std.Value.lte std.Bool |> std.Bool.thenSome (std.Bool.describe raw))
                              (raw |> std.Value.lte org.nixos.nix.Null |> std.Bool.thenSome "null")
                              (raw |> std.Value.lte org.nixos.nix.Path |> std.Bool.thenSome (org.nixos.nix.Path.describe raw))
                            ]
                            |> std.Option.unwrapOr (std.Value.describe raw)
                          )
                          (
                            metadata:
                            let
                              inherit (metadata.std.object) slots;
                              keys = slots |> std.Attrs.keys |> std.List.filter (name: !std.kernel.slot.isParent name);
                            in
                            std.Option.anyOf [
                              (
                                !std.Value.isLattice raw && (raw |> std.Value.lte ({ describe = std.String; } |> std.Value.open))
                                |> std.Bool.thenSome raw.describe
                              )
                              (
                                std.List.isEmpty keys
                                |> std.Bool.thenSome (std.Value.isLattice raw |> std.Bool.branch (std.Value.describe raw) "{ }")
                              )
                              (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                            ]
                            |> std.Option.unwrapOr (
                              keys
                              |> std.List.map (
                                key:
                                "${annotateKey slots.${key} key} = ${
                                  describeAt maxDepth (remaining |> std.Integer.sub 1) raw.${key}
                                }"
                              )
                              |> formatEntries
                            )
                          )
                    );
                in
                std.Function.of std.Integer.NonNegative std.Function (
                  maxDepth: value: describeAt maxDepth maxDepth value
                )
              );
        }
    );
}
