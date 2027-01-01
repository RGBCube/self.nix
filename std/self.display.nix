{ std, org }:
{
  Displayable =
    std.document ''
      Human-facing string formatting (`display`).
    ''
    <| std.alias [
      "Show"
      "Display"
    ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Displayable = {
            implements = self.target |> std.test.implements std.Displayable;
            returnsString =
              self.values
              |> std.test.forAll "std.Displayable.returnsString" (
                value: value |> self.target.display |> std.Contract.lte std.String
              );
          };
        })
      )
      <| {
        display = std.Contract.abstract std.Function;
      }
    );

  Describable =
    std.document ''
      Developer-facing representation formatting (`describe`).
    ''
    <| std.alias [
      "Debug"
      "Inspect"
    ]
    <| std.define (
      self:
      std.test (
        std.define (self: {
          test- = std.Test;

          cases.std.Describable = {
            implements = self.target |> std.test.implements std.Describable;
            returnsString =
              self.values
              |> std.test.forAll "std.Describable.returnsString" (
                value: value |> self.target.describe |> std.Contract.lte std.String
              );
          };
        })
      )
      <| {
        describe = std.Contract.abstract std.Function;
      }
    );

  display =
    std.document ''
      Formats a custom displayable instance (`{ display : String; ... }`) or a displayable primitive (`std.String`, `std.Integer`, `std.Float`, `std.Bool`, `org.nixos.nix.Path`) as a human-facing `std.String`.
    ''
    <| std.test {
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
      rejectsContractObject = std.Integer |> std.display |> std.test.throws;
      rejectsFunction = (value: value) |> std.display |> std.test.throws;
      rejectsAttrs = { a = 1; } |> std.display |> std.test.throws;
    }
    <| (
      value:
      std.Bool.cond [
        {
          when = std.Contract.is value;
          value = throw "std.display: value ${value |> std.describe} is not displayable";
        }
        {
          when = value |> std.Contract.lte ({ display = std.String; } |> std.Contract.open);
          value = value.display;
        }
        {
          when = value |> std.Contract.lte std.String;
          value = value |> std.String.display;
        }
        {
          when = value |> std.Contract.lte std.Integer;
          value = value |> std.Integer.display;
        }
        {
          when = value |> std.Contract.lte std.Float;
          value = value |> std.Float.display;
        }
        {
          when = value |> std.Contract.lte std.Bool;
          value = value |> std.Bool.display;
        }
        {
          when = value |> std.Contract.lte org.nixos.nix.Path;
          value = value |> org.nixos.nix.Path.display;
        }
      ] (throw "std.display: value ${value |> std.describe} is not displayable")
    );

  describe =
    std.document ''
      Formats any Nix value or Self object into a pretty multi-line developer-facing string with slot provenance annotations (`inherited from`, `resent from`, `overrides`), stripping `__metadata` and `parent-` views, catching throwing slots, honoring `std.describe.opaque` annotations, and capping recursion at depth 4; call `std.describe.withDepth <depth>` to override.
    ''
    <| std.define (
      describeSelf:
      std.test {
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
          |> std.test.eq (
            [
              "{"
              "  broken = <error>;"
              "  fn = <function>;"
              "  inherited (inherited from $.base) = 1;"
              "  overridden (overrides $.base) = 20;"
              "  own = 2;"
              "  resent (resent from $.base) = 105;"
              "}"
            ]
            |> std.String.join "\n"
          );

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
          |> std.test.eq "{\n  value (inherited from $.first, $.second) = <error>;\n}";

        fallsBackToParentSlotNameForLocalRoot =
          std.object {
            base- = std.object {
              inherited = 1;
            };
            own = 2;
          }
          |> describeSelf
          |> std.test.eq "{\n  inherited (inherited from $.base-) = 1;\n  own = 2;\n}";

        truncatesWithHint =
          {
            level1 = {
              level2 = {
                leaf = 1;
              };
            };
          }
          |> describeSelf.withDepth 1
          |> std.test.eq "{\n  level1 = <depth 1 reached; override with std.describe.withDepth <depth>>;\n}";

        handlesCoinductiveObject =
          let
            described = std.Integer.Sum |> describeSelf.withDepth 2;
          in
          (described |> std.String.contains "empty (overrides $.std.Reducible) = 0;")
          && (
            described
            |> std.String.contains "Dual (inherited from $.std.Reducible) = {\n    Dual (inherited from $.reducible-) = <depth 2 reached; override with std.describe.withDepth <depth>>;"
          )
          |> std.test.ok;

        handlesAbstractPrototypes =
          (
            std.fs.File
            |> describeSelf
            |> std.String.contains "readTrimmed (inherited from $.std.fs.File.prototype-) = std.Contract.Abstract;"
          )
          && (
            std.Optic
            |> describeSelf.withDepth 2
            |> std.String.contains "invert (inherited from $.std.Optic.prototype-) = std.Contract.Abstract;"
          )
          && (std.Optic.Lens |> describeSelf) == "<function>"
          |> std.test.ok;

        handlesTaggedValues =
          (std.Option.None |> describeSelf) == "std.Option.None"
          && (std.Unit |> describeSelf) == "std.Unit"
          && (std.Option.Some 67 |> describeSelf) == "std.Option.Some 67"
          && (std.Option.Some (-5) |> describeSelf) == "std.Option.Some (-5)"
          && (std.Option.Some (std.Option.Some 67) |> describeSelf) == "std.Option.Some (std.Option.Some 67)"
          && (std.Option.Some std.Option.None |> describeSelf) == "std.Option.Some std.Option.None"
          && (std.Option.Some (throw "boom") |> describeSelf) == "std.Option.Some <error>"
          &&
            (std.Option.Some (std.Option.Some 67) |> describeSelf.withDepth 1)
            == "std.Option.Some <depth 1 reached; override with std.describe.withDepth <depth>>"
          &&
            (
              {
                accent = std.Option.Some {
                  a = 1;
                  b = 2;
                };
              }
              |> describeSelf
            ) == (
              [
                "{"
                "  accent = std.Option.Some {"
                "    a = 1;"
                "    b = 2;"
                "  };"
                "}"
              ]
              |> std.String.join "\n"
            )
          |> std.test.ok;

        handlesThrowingPlainValues =
          (
            {
              boom = throw "oops";
              ok = 1;
            }
            |> describeSelf
          ) == "{\n  boom = <error>;\n  ok = 1;\n}"
          &&
            (
              [
                1
                (throw "oops")
              ]
              |> describeSelf
            ) == "[\n  1\n  <error>\n]"
          &&
            (
              std.object {
                a = 1;
                describe = throw "boom";
              }
              |> describeSelf
            ) == "{\n  a = 1;\n  describe = <error>;\n}"
          |> std.test.ok;

        handlesOpaqueAnnotations =
          std.object {
            opaqueDefault = describeSelf.opaque true <| std.atom (throw "must stay lazy");
            opaqueObj = describeSelf.opaque "<secret>" <| { hidden = throw "must stay lazy"; };
            opaqueSlot = describeSelf.opaque "<pkgs>" <| std.atom (throw "must stay lazy");
          }
          |> describeSelf
          |> std.test.eq "{\n  opaqueDefault = <opaque>;\n  opaqueObj = <secret>;\n  opaqueSlot = <pkgs>;\n}";

        describesStdWithoutCrashing =
          (std |> describeSelf.withDepth 2 |> std.String.contains "  test = {") |> std.test.ok;

        negativeDepthThrows = { a = 1; } |> describeSelf.withDepth (-1) |> std.test.throws;

        customInstance =
          std.object {
            name = "alice";
            describe = "User(alice)";
          }
          |> describeSelf
          |> std.test.eq "User(alice)";

        indentsMultilineCustomDescribe =
          {
            user = std.object {
              describe = "User(\n  alice\n)";
            };
          }
          |> describeSelf
          |> std.test.eq "{\n  user = User(\n    alice\n  );\n}";

        formatsStructuredValues =
          {
            bound = std.Contract.Bound.gt 0;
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
          |> std.test.eq (
            [
              "{"
              "  bound = >0;"
              "  callable = <function>;"
              "  drv = <derivation hello-1.0>;"
              "  emptyAttrs = { };"
              "  emptyList = [ ];"
              "  list = ["
              "    1"
              "    \"hi\""
              "  ];"
              "  structured = <function { alpha, beta? }>;"
              "}"
            ]
            |> std.String.join "\n"
          );
      }
      <|
        std.callable (describeSelf.withDepth 4)
        // {
          opaque =
            std.document "Metadata annotation marking an object or slot as opaque to `std.describe` (`std.describe.opaque \"<label>\" <| value`)."
            <| {
              annotation- = std.Annotation;
            };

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

                  indentMultiline = indent: text: text |> std.String.replace "\n" "\n${indent}";

                  formatOpaque =
                    indent: label:
                    label
                    |> std.Contract.lte std.String
                    |> std.Bool.branch label "<opaque>"
                    |> indentMultiline indent;

                  formatBlock =
                    open: close: indent: lines:
                    "${open}\n${lines |> std.String.join "\n"}\n${indent}${close}";

                  describeAt =
                    maxDepth: remaining: indent: value:
                    let
                      truncated = "<depth ${std.Integer.display maxDepth} reached; override with std.describe.withDepth <depth>>";
                      childIndent = "${indent}  ";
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
                              (
                                std.Contract.is raw
                                |> org.nixos.nix.eval.try
                                |> std.Option.unwrapOr false
                                |> std.Bool.thenSome (std.Contract.describe raw |> indentMultiline indent)
                              )
                              (
                                std.atom.implicit.derivation raw
                                |> org.nixos.nix.eval.try
                                |> std.Option.unwrapOr false
                                |> std.Bool.thenSome "<derivation ${
                                  raw.name or "unnamed"
                                  |> org.nixos.nix.eval.try
                                  |> std.Option.filter (std.Contract.lte std.String)
                                  |> std.Option.unwrapOr "unnamed"
                                }>"
                              )
                              (
                                std.callable.isWrapper raw
                                |> org.nixos.nix.eval.try
                                |> std.Option.unwrapOr false
                                |> std.Bool.thenSome (std.Function.describe raw)
                              )
                              (
                                raw
                                |> std.Contract.tag.of
                                |> std.Option.map (
                                  { name, payload }:
                                  payload
                                  |> std.Option.mapOr name (
                                    inner:
                                    remaining
                                    |> std.Integer.lte 0
                                    |> std.Bool.branch truncated (
                                      let
                                        rendered = describeAt maxDepth (remaining |> std.Integer.sub 1) indent inner;
                                        needsParens =
                                          inner
                                          |> org.nixos.nix.eval.try
                                          |> std.Option.any (
                                            evaluated:
                                            ((evaluated |> std.Contract.lte std.Integer) && (evaluated |> std.Integer.lt 0))
                                            || ((evaluated |> std.Contract.lte std.Float) && (evaluated |> std.Float.lt 0.0))
                                            || (
                                              (remaining |> std.Integer.gt 1)
                                              && (
                                                evaluated |> std.Contract.tag.of |> std.Option.any ({ payload, ... }: payload |> std.Option.isSome)
                                              )
                                            )
                                          );
                                      in
                                      "${name} ${needsParens |> std.Bool.branch "(${rendered})" rendered}"
                                    )
                                  )
                                )
                              )
                              (
                                raw
                                |> std.Contract.lte std.Attrs
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (std.Attrs.isEmpty raw |> std.Bool.thenSome "{ }")
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr (
                                    raw
                                    |> std.Attrs.entries
                                    |> std.List.map (
                                      { name, value }:
                                      "${childIndent}${name} = ${describeAt maxDepth (remaining |> std.Integer.sub 1) childIndent value};"
                                    )
                                    |> formatBlock "{" "}" indent
                                  )
                                )
                              )
                              (raw |> std.Contract.check std.Function |> std.Option.map std.Function.describe)
                              (
                                raw
                                |> std.Contract.lte std.List
                                |> std.Bool.thenSome (
                                  std.Option.anyOf [
                                    (std.List.isEmpty raw |> std.Bool.thenSome "[ ]")
                                    (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                                  ]
                                  |> std.Option.unwrapOr (
                                    raw
                                    |> std.List.map (
                                      item: "${childIndent}${describeAt maxDepth (remaining |> std.Integer.sub 1) childIndent item}"
                                    )
                                    |> formatBlock "[" "]" indent
                                  )
                                )
                              )
                              (raw |> std.Contract.check std.String |> std.Option.map std.String.describe)
                              (raw |> std.Contract.check std.Integer |> std.Option.map std.Integer.describe)
                              (raw |> std.Contract.check std.Float |> std.Option.map std.Float.describe)
                              (raw |> std.Contract.check std.Bool |> std.Option.map std.Bool.describe)
                              (raw |> std.Contract.check org.nixos.nix.Null |> std.Option.map (std.Function.const "null"))
                              (raw |> std.Contract.check org.nixos.nix.Path |> std.Option.map org.nixos.nix.Path.describe)
                            ]
                            |> std.Option.unwrapOr (std.Contract.describe raw |> indentMultiline indent)
                          )
                          (
                            metadata:
                            let
                              inherit (metadata.std.object) slots;
                              keys = slots |> std.Attrs.keys |> std.List.filter (name: !std.kernel.slot.isParent name);
                            in
                            std.Option.anyOf [
                              (raw |> describeSelf.opaque.of |> std.Option.map (formatOpaque indent))
                              (
                                !std.Contract.is raw && (raw |> std.Attrs.containsKey "describe")
                                |> std.Bool.thenSome raw.describe
                                |> std.Option.flatMap org.nixos.nix.eval.try
                                |> std.Option.filter (std.Contract.lte std.String)
                                |> std.Option.map (indentMultiline indent)
                              )
                              (
                                std.List.isEmpty keys
                                |> std.Bool.thenSome (
                                  std.Bool.cond [
                                    {
                                      when = std.Contract.is raw;
                                      value = std.Contract.describe raw |> indentMultiline indent;
                                    }
                                    {
                                      when = std.callable.is raw;
                                      value = std.Function.describe raw;
                                    }
                                  ] "{ }"
                                )
                              )
                              (remaining |> std.Integer.lte 0 |> std.Bool.thenSome truncated)
                            ]
                            |> std.Option.unwrapOr (
                              keys
                              |> std.List.map (
                                key:
                                "${childIndent}${annotateKey slots.${key} key} = ${
                                  slots.${key}
                                  |> describeSelf.opaque.ofSlot
                                  |> std.Option.mapOr (describeAt maxDepth (remaining |> std.Integer.sub 1) childIndent raw.${key}) (
                                    formatOpaque childIndent
                                  )
                                };"
                              )
                              |> formatBlock "{" "}" indent
                            )
                          )
                    );
                in
                std.Function.Contract std.Integer.NonNegative std.Function (
                  maxDepth: value: describeAt maxDepth maxDepth "" value
                )
              );
        }
    );
}
