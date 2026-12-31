directory:
(
  lobby:
  let
    lobby' = lobby (builtins.functionArgs lobby |> builtins.mapAttrs (key: _: lobby'.${key}));
  in
  lobby'.std.kernel.object (
    lobby'.std.kernel.discover directory |> lobby'.std.kernel.expression.merge { stage0- = lobby'; }
  )
)
  (
    { std, org }:
    {
      org.nixos.nix = {
        Path.readDir = builtins.readDir;
        eval.try =
          value: builtins.tryEval value |> ({ success, value }: success |> std.Bool.thenSome value);
      };

      std.__builtins = std.kernel.expression.atom builtins;

      std.seq = builtins.seq;

      std.Integer.display = builtins.toString;

      std.Function = {
        fix =
          fn:
          let
            fixed = fn fixed;
          in
          fixed;
        id = value: value;
        const = value: _: value;
        applyIf =
          cond: fn: value:
          cond |> std.Bool.branch (fn value) value;
        applyIfBy =
          pred: fn: value:
          pred value |> std.Bool.branch (fn value) value;
        applyIfNotBy =
          pred: fn: value:
          pred value |> std.Bool.branch value (fn value);
        arguments = builtins.functionArgs;
        callWith = scope: fn: fn (scope |> std.Attrs.intersect (std.Function.arguments fn));
      };

      std.callable = fn: { __functor = _: fn; };

      std.throwIf =
        cond: message: value:
        cond |> std.Bool.branch (throw message) value;

      std.Bool = {
        branch =
          consequence: alternative: cond:
          if cond then consequence else alternative;
        thenSome = value: std.Bool.branch (std.Option.Some value) std.Option.None;
        thenList = list: std.Bool.branch list std.List.empty;
        thenAttrs = attrs: std.Bool.branch attrs { };
      };

      std.Option = {
        None = {
          __tag = "std.Option.None";
        };
        Some = value: {
          __tag = "std.Option.Some";
          __value = value;
        };
        isEmpty = std.Option.mapOr true (std.Function.const false);
        mapOr =
          default: fn: option:
          option ? __tag && option.__tag == "std.Option.Some" |> std.Bool.branch (fn option.__value) default;
        expect' = message: std.Option.mapOr (throw message) std.Function.id;
        unwrap' = std.Option.expect' "std.Option.unwrap': called on None";
        unwrapOr = default: std.Option.mapOr default std.Function.id;
        map = fn: std.Option.mapOr std.Option.None (value: std.Option.Some (fn value));
        flatMap = fn: std.Option.mapOr std.Option.None fn;
        filter = pred: std.Option.flatMap (value: pred value |> std.Bool.thenSome value);
        toList = std.Option.mapOr [ ] (value: [ value ]);
      };

      std.List = {
        empty = [ ];
        isEmpty = list: list == [ ];
        length = builtins.length;
        head' = builtins.head;
        tail' = builtins.tail;
        map = builtins.map;
        filter = builtins.filter;
        flatMap = builtins.concatMap;
        flatten = builtins.concatLists;
        any = builtins.any;
        all = builtins.all;
        contains = builtins.elem;
        generate = builtins.genList;
        get' = index: list: builtins.elemAt list index;
        fold =
          init: fn: list:
          std.seq init (builtins.foldl' fn init list);
        filterMap = fn: std.List.flatMap (item: fn item |> std.Option.toList);
        partition =
          pred: list:
          builtins.partition pred list
          |> (
            { right, wrong }:
            {
              matched = right;
              rest = wrong;
            }
          );
        unique = std.List.fold [ ] (
          acc: item: std.List.contains item acc |> std.Bool.branch acc (acc ++ [ item ])
        );
        minBy =
          lt: list:
          !std.List.isEmpty list
          |> std.Bool.thenSome (
            std.List.tail' list
            |> std.List.fold (std.List.head' list) (best: item: lt item best |> std.Bool.branch item best)
          );
        min = std.List.minBy (left: right: left < right);
        take = count: list: std.List.generate (index: list |> std.List.get' index) count;
        enumerate =
          list:
          std.List.generate (index: {
            inherit index;
            value = list |> std.List.get' index;
          }) (std.List.length list);
        find =
          pred: list:
          let
            length = std.List.length list;
          in
          std.Function.fix (
            step: index:
            index < length
            |> std.Bool.thenSome (list |> std.List.get' index)
            |> std.Option.flatMap (item: pred item |> std.Bool.branch (std.Option.Some item) (step (index + 1)))
          ) 0;
      };

      std.Attrs = {
        keys = builtins.attrNames;
        values = builtins.attrValues;
        fromEntries = builtins.listToAttrs;
        map = fn: std.Attrs.imap (_: fn);
        imap = builtins.mapAttrs;
        containsKey = key: attrs: attrs ? ${key};
        get = key: attrs: attrs ? ${key} |> std.Bool.thenSome attrs.${key};
        fromKeys =
          fn: keys:
          keys
          |> std.List.map (name: {
            inherit name;
            value = fn name;
          })
          |> std.Attrs.fromEntries;
        entries = attrs: attrs |> std.Attrs.imap (name: value: { inherit name value; }) |> std.Attrs.values;
        intersect = builtins.intersectAttrs;
      };

      std.String = {
        join = builtins.concatStringsSep;
        length = builtins.stringLength;
        startsWith = prefix: text: builtins.substring 0 (std.String.length prefix) text == prefix;
        endsWith = suffix: text: !(text |> std.String.stripEnd suffix |> std.Option.isEmpty);
        stripEnd =
          suffix: text:
          let
            textLength = std.String.length text;
            suffixLength = std.String.length suffix;
          in
          textLength >= suffixLength
          && builtins.substring (textLength - suffixLength) suffixLength text == suffix
          |> std.Bool.thenSome (builtins.substring 0 (textLength - suffixLength) text);
        split =
          let
            special = [
              "\\"
              "["
              "{"
              "("
              ")"
              "^"
              "$"
              "?"
              "*"
              "+"
              "|"
              "."
            ];
            chars = text: std.List.generate (index: builtins.substring index 1 text) (std.String.length text);
            escapeRegex =
              text:
              chars text
              |> std.List.map (char: std.List.contains char special |> std.Bool.branch "\\${char}" char)
              |> std.String.join "";
          in
          separator: text:
          separator == ""
          |> std.Bool.branch (chars text) (
            builtins.split (escapeRegex separator) text |> std.List.filter builtins.isString
          );
      };

      std.Seal = std.callable (
        {
          label ? "sealed",
          error ? "std.Seal: invalid key",
        }:
        let
          challenge = {
            _ = _: label;
          };
          response = {
            _ = _: error;
          };
        in
        {
          seal =
            payload:
            {
              ${label} =
                candidate:
                candidate == challenge
                |> std.Bool.branch {
                  inherit response payload;
                } (throw error);
            }
            |> std.Attrs.values
            |> std.List.head';
          unseal =
            box:
            builtins.isFunction box
            |> std.Bool.branch (
              org.nixos.nix.eval.try (box challenge)
              |> std.Option.filter (
                result: builtins.isAttrs result && result ? response && result.response == response
              )
              |> std.Option.map ({ payload, ... }: payload)
            ) std.Option.None;
        }
      );

      std.Path = {
        root = std.List.empty;
        display = path: [ "$" ] ++ path |> std.String.join ".";
        of = std.kernel.pathOf;
        of' = value: std.Path.of value |> std.Option.expect' "std.Path.of': expected an object";
      };

      std.kernel =
        let
          metadata =
            let
              slot = "__metadata";
              seal = std.Seal {
                label = "STOP! Do not manually inspect me! Feed me to std.describe";
                error = "std.kernel: sealed metadata";
              };
              project =
                key: value:
                value
                |> std.Attrs.get slot
                |> std.Option.flatMap seal.unseal
                |> std.Option.map (payload: payload.${key});
            in
            {
              inherit slot;
              attach =
                {
                  public,
                  private,
                }:
                {
                  ${slot} = seal.seal {
                    inherit public private;
                  };
                };
              public = project "public";
              private = project "private";
            };

          freshIdentity = _: { __id = _: null; };
        in
        {
          expression = {
            make = kind: fields: fields // { __self = kind; };
            is = std.Attrs.containsKey "__self";
            kindOf = value: value.__self;
            isKind = kind: value: std.kernel.expression.is value && std.kernel.expression.kindOf value == kind;
            empty = std.kernel.expression.make "empty" { };
            define = std.Function.applyIfNotBy (std.kernel.expression.isKind "define") (
              fn: std.kernel.expression.make "define" { inherit fn; }
            );
            merge =
              right: left:
              std.kernel.expression.make "merge" {
                fst = left;
                snd = right;
              };
            resend = fn: std.kernel.expression.make "resend" { inherit fn; };
            atom = value: std.kernel.expression.make "atom" { inherit value; };
            final = value: std.kernel.expression.make "final" { inherit value; };
            metadata = metadata: value: std.kernel.expression.make "metadata" { inherit metadata value; };
          };

          implicitAtoms = {
            evaluated = std.kernel.isObject;
            tag = std.Attrs.containsKey "__tag";
            derivation = attrs: builtins.isAttrs attrs && attrs ? type && attrs.type == "derivation";
          };

          isObject = value: !(value |> std.kernel.metadataOf |> std.Option.isEmpty);
          isAtom = value: std.kernel.implicitAtoms |> std.Attrs.values |> std.List.any (pred: pred value);

          slot = {
            isParent = std.String.endsWith "-";
            isInternal = std.String.startsWith "__";
            isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isInternal name;
            isDefined = name: !std.kernel.slot.isParent name && name != metadata.slot;

            names =
              layers:
              layers
              |> std.List.filterMap (
                { body, ... }: body.kind == "attrs" |> std.Bool.thenSome (body.value |> std.Attrs.keys)
              )
              |> std.List.flatten
              |> std.List.unique;

            definitions =
              slotName: layers:
              layers
              |> std.List.filterMap (
                entry:
                entry.body.kind == "attrs"
                |> std.Bool.thenSome entry.body.value
                |> std.Option.flatMap (std.Attrs.get slotName)
                |> std.Option.map (
                  std.kernel.definition.flatten {
                    inherit (entry) parentDepth source;
                  }
                )
              )
              |> std.List.flatten;
          };

          definition = {
            body = {
              attrs = value: {
                kind = "attrs";
                inherit value;
              };
              define = fn: {
                kind = "define";
                inherit fn;
              };
              resend = fn: {
                kind = "resend";
                inherit fn;
              };
              atom = value: {
                kind = "atom";
                inherit value;
              };
            };

            isObject = { body, ... }: body.kind == "attrs" || body.kind == "define";
            isResend = { body, ... }: body.kind == "resend";

            lessDepth = left: right: left.parentDepth < right.parentDepth;
            sameDepth = left: right: left.parentDepth == right.parentDepth;
            minDepth =
              entries:
              entries
              |> std.List.map ({ parentDepth, ... }: parentDepth)
              |> std.List.min
              |> std.Option.unwrapOr 0;

            splitShallowest =
              entries:
              let
                minLayer = entries |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
              in
              entries
              |> std.List.partition (std.kernel.definition.sameDepth minLayer)
              |> (
                { matched, rest }:
                {
                  inherit minLayer rest;
                  top = matched;
                }
              );

            # Classifies a slot's definitions: when all non-resend definitions at the shallowest depth are objects,
            # returns `Some { objectDefinitions; resends; }` (shadowing any deeper non-object definitions).
            classifyObject =
              definitions:
              definitions
              |> std.List.partition std.kernel.definition.isResend
              |> (
                { matched, rest }:
                !std.List.isEmpty rest
                && ((std.kernel.definition.splitShallowest rest).top |> std.List.all std.kernel.definition.isObject)
                |> std.Bool.thenSome (
                  let
                    nonObjects = rest |> std.List.filter (entry: !std.kernel.definition.isObject entry);
                  in
                  {
                    resends = matched;
                    objectDefinitions =
                      std.List.isEmpty nonObjects
                      |> std.Bool.branch rest (
                        let
                          barrier = nonObjects |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                        in
                        rest
                        |> std.List.filter (
                          entry: std.kernel.definition.isObject entry && std.kernel.definition.lessDepth entry barrier
                        )
                      );
                  }
                )
              );

            collectMetadata = definitions: definitions |> std.List.flatMap ({ metadata, ... }: metadata);

            attachMetadata =
              extraMetadata:
              std.Function.applyIfNotBy (entries: std.List.isEmpty extraMetadata || std.List.isEmpty entries) (
                entries:
                [ (std.List.head' entries // { metadata = extraMetadata ++ (std.List.head' entries).metadata; }) ]
                ++ std.List.tail' entries
              );

            flatten =
              {
                parentDepth ? 0,
                metadata ? std.List.empty,
                source ? std.Option.None,
                final ? false,
              }:
              value:
              let
                entry = body: {
                  inherit
                    parentDepth
                    metadata
                    source
                    final
                    body
                    ;
                };
              in
              std.kernel.expression.is value
              |>
                std.Bool.branch
                  (
                    std.Attrs.get (std.kernel.expression.kindOf value) {
                      empty = std.List.empty;
                      define = [ (entry (std.kernel.definition.body.define value.fn)) ];
                      resend = [ (entry (std.kernel.definition.body.resend value.fn)) ];
                      atom = [
                        (entry (
                          std.kernel.definition.body.atom (
                            std.Function.fix (
                              unwrap: std.Function.applyIfBy (std.kernel.expression.isKind "atom") (inner: unwrap inner.value)
                            ) value.value
                          )
                        ))
                      ];
                      final =
                        value.value
                        |> std.kernel.definition.flatten {
                          inherit parentDepth metadata source;
                          final = true;
                        };
                      merge =
                        let
                          next = {
                            inherit parentDepth source final;
                          };
                        in
                        (value.fst |> std.kernel.definition.flatten next)
                        ++ (value.snd |> std.kernel.definition.flatten next)
                        |> std.kernel.definition.attachMetadata metadata;
                      metadata =
                        value.value
                        |> std.kernel.definition.flatten {
                          inherit parentDepth source final;
                          metadata =
                            metadata ++ (value.metadata |> std.kernel.definition.flatten { inherit parentDepth source; });
                        };
                    }
                    |> std.Option.expect' "std.kernel.definition.flatten: unknown expression kind '${builtins.toString (std.kernel.expression.kindOf value)}'"
                  )
                  [
                    (entry (
                      builtins.isAttrs value && !std.kernel.isAtom value
                      |> std.Bool.branch (std.kernel.definition.body.attrs value) (std.kernel.definition.body.atom value)
                    ))
                  ];

            ofParent =
              resolved:
              metadata.private resolved.target
              |> std.Option.mapOr (resolved.target |> std.kernel.definition.flatten { }) (
                { definitions, ... }: definitions
              );

            checkFinal =
              path: definitions: value:
              definitions
              |> std.List.filter ({ final, ... }: final)
              |> std.List.minBy (left: right: right.parentDepth < left.parentDepth)
              |> std.Option.mapOr value (
                finalEntry:
                let
                  violated =
                    definitions
                    |> std.List.any (
                      entry:
                      entry.parentDepth < finalEntry.parentDepth
                      || (entry.parentDepth == finalEntry.parentDepth && !entry.final)
                    );
                  origin =
                    finalEntry.source
                    |> std.Option.mapOr "" (source: " (declared final in ${std.Path.display source})");
                in
                value
                |> std.throwIf violated "std.kernel: cannot override final slot ${std.Path.display path}${origin}"
              );

            resolveWith =
              path: definitions:
              std.Function.fix (
                step: remaining:
                !std.List.isEmpty remaining
                |> std.Bool.thenSome (std.kernel.definition.splitShallowest remaining)
                |> std.Option.flatMap (
                  shallow:
                  let
                    winner = std.List.head' shallow.top;
                  in
                  (
                    winner.body.kind == "resend"
                    |>
                      std.Bool.branch
                        (
                          step shallow.rest
                          |> std.Option.expect' "std.kernel: resend used on ${std.Path.display path} with no earlier definition"
                          |> (
                            { value, ... }:
                            std.Option.Some {
                              value = winner.body.fn value;
                              inherit (winner) parentDepth;
                            }
                          )
                        )
                        (
                          std.Option.Some {
                            value =
                              winner.body.kind == "define"
                              |> std.Bool.branch (std.kernel.expression.define winner.body.fn) winner.body.value;
                            inherit (winner) parentDepth;
                          }
                        )
                  )
                  |> std.throwIf (std.List.length shallow.top > 1) (
                    "std.kernel: ambiguous slot ${std.Path.display path}: ${std.Integer.display (std.List.length shallow.top)} definitions "
                    + "at depth ${std.Integer.display shallow.minLayer.parentDepth}; "
                    + "disambiguate by overriding on the child"
                  )
                )
              ) definitions
              |> std.kernel.definition.checkFinal path definitions;

            resolve =
              path: definitions:
              std.kernel.definition.resolveWith path definitions
              |> std.Option.mapOr std.kernel.expression.empty ({ value, ... }: value);
          };

          metadataOf = metadata.public;

          metadataOf' =
            value:
            std.kernel.metadataOf value |> std.Option.expect' "std.kernel.metadataOf': expected an object";

          pathOf = value: value |> metadata.private |> std.Option.map ({ path, ... }: path);

          pathOf' =
            value: std.kernel.pathOf value |> std.Option.expect' "std.kernel.pathOf': expected an object";

          object =
            definition:
            let
              rootIdentity = freshIdentity null;

              parentPath =
                ownerPath: slotName: target:
                metadata.private target
                |> std.Option.filter (private: private.root.identity == rootIdentity)
                |> std.Option.flatMap (std.Function.const (std.Path.of target))
                |> std.Option.unwrapOr (ownerPath ++ [ slotName ]);

              collectLayers =
                self: path: definitions:
                let
                  expand = std.List.flatMap (
                    entry:
                    entry.body.kind == "define"
                    |> std.Bool.branch (
                      entry.body.fn self
                      |> std.kernel.definition.flatten {
                        inherit (entry) parentDepth source final;
                      }
                      |> expand
                      |> std.kernel.definition.attachMetadata entry.metadata
                    ) [ entry ]
                  );

                  # Self 3.0 diamond rule: walk the parent DAG and deduplicate visits to the same evaluated
                  # ancestor object (by per-object identity token), keeping its deepest topological depth so
                  # descendants always override their ancestors.
                  collectTree =
                    baseParentDepth: currentPath: currentDefinitions:
                    let
                      expanded = currentDefinitions |> expand;
                      resolvedParents =
                        expanded
                        |> std.kernel.slot.names
                        |> std.List.filter std.kernel.slot.isParent
                        |> std.List.filterMap (
                          slotName:
                          expanded
                          |> std.kernel.slot.definitions slotName
                          |> std.kernel.definition.resolveWith (currentPath ++ [ slotName ])
                          |> std.Option.map (resolved: {
                            name = slotName;
                            value = {
                              inherit (resolved) parentDepth;
                              target = resolved.value;
                            };
                          })
                        )
                        |> std.Attrs.fromEntries;

                      parentNodes =
                        resolvedParents
                        |> std.Attrs.entries
                        |> std.List.flatMap (
                          { name, value }:
                          let
                            childParentDepth = baseParentDepth + value.parentDepth + 1;
                            targetPath = value.target |> parentPath currentPath name;
                            subtree = collectTree childParentDepth targetPath (std.kernel.definition.ofParent value);
                            ownDepth = std.kernel.definition.minDepth subtree.expanded;
                          in
                          [
                            {
                              identity = metadata.private value.target |> std.Option.map ({ identity, ... }: identity);
                              parentDepth = childParentDepth;
                              entries =
                                subtree.expanded
                                |> std.List.map (
                                  entry:
                                  entry
                                  // {
                                    source = std.Option.Some (
                                      entry.parentDepth == ownDepth
                                      |> std.Bool.branch targetPath (entry.source |> std.Option.unwrapOr targetPath)
                                    );
                                  }
                                );
                            }
                          ]
                          ++ subtree.parentNodes
                        );
                    in
                    {
                      inherit expanded resolvedParents parentNodes;
                    };

                  deduplicateParents = std.List.fold std.List.empty (
                    acc: node:
                    !std.Option.isEmpty node.identity
                    && (acc |> std.List.any (existing: existing.identity == node.identity))
                    |> std.Bool.branch (
                      acc
                      |> std.List.map (
                        existing:
                        existing.identity == node.identity && existing.parentDepth < node.parentDepth
                        |> std.Bool.branch node existing
                      )
                    ) (acc ++ [ node ])
                  );

                  tree = collectTree 0 path definitions;
                  parentLayers =
                    tree.parentNodes
                    |> deduplicateParents
                    |> std.List.flatMap (
                      node:
                      node.entries
                      |> std.List.map (entry: entry // { parentDepth = entry.parentDepth + node.parentDepth; })
                    );
                in
                {
                  inherit (tree) expanded resolvedParents;
                  layers = tree.expanded ++ parentLayers;
                };

              instantiate =
                {
                  self,
                  path,
                  identity,
                  definitions,
                }:
                let
                  collected = definitions |> collectLayers self path;
                  inherit (collected) layers;

                  definedSlotNames =
                    layers
                    |> std.kernel.slot.names
                    |> std.List.filter std.kernel.slot.isDefined
                    |> std.throwIf (
                      std.List.isEmpty path && (layers |> std.kernel.slot.names |> std.List.contains "self")
                    ) "std.kernel: root cannot define a slot named 'self' (reserved for object receiver)";

                  allSlotNames = definedSlotNames |> std.List.filter std.kernel.slot.isRegular;

                  definitionsBySlot =
                    definedSlotNames |> std.Attrs.fromKeys (name: layers |> std.kernel.slot.definitions name);

                  classifiedBySlot =
                    definedSlotNames
                    |> std.Attrs.fromKeys (name: std.kernel.definition.classifyObject definitionsBySlot.${name});

                  slots =
                    definedSlotNames
                    |> std.Attrs.fromKeys (
                      slotName:
                      let
                        slotPath = path ++ [ slotName ];
                        slotDefinitions = definitionsBySlot.${slotName};
                      in
                      classifiedBySlot.${slotName}
                      |> std.Option.mapOr (std.kernel.definition.resolve slotPath slotDefinitions) (
                        { objectDefinitions, resends }:
                        let
                          childObject = evaluateObject (freshIdentity null) slotPath objectDefinitions;
                        in
                        std.List.isEmpty resends
                        |> std.Bool.branch childObject (
                          std.kernel.definition.resolve slotPath (
                            [
                              {
                                inherit (objectDefinitions |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap')
                                  parentDepth
                                  source
                                  ;
                                final = objectDefinitions |> std.List.any ({ final, ... }: final);
                                metadata = std.List.empty;
                                body = std.kernel.definition.body.atom childObject;
                              }
                            ]
                            ++ resends
                          )
                        )
                      )
                      |> std.kernel.definition.checkFinal slotPath slotDefinitions
                    );

                  parentViews =
                    collected.resolvedParents
                    |> std.Attrs.map (
                      resolved:
                      instantiate {
                        inherit path self;
                        identity =
                          metadata.private resolved.target
                          |> std.Option.mapOr (freshIdentity null) ({ identity, ... }: identity);
                        definitions = std.kernel.definition.ofParent resolved;
                      }
                    );

                  ownDepth = std.kernel.definition.minDepth collected.expanded;

                  evaluateMetadata = ownerPath: evaluateObject (freshIdentity null) (ownerPath ++ [ "__metadata" ]);

                  regularSlotInfo =
                    slotName:
                    let
                      rawDefinitions = definitionsBySlot.${slotName};
                      hasDefinitions = !(org.nixos.nix.eval.try (std.List.length rawDefinitions) |> std.Option.isEmpty);
                      entries =
                        hasDefinitions
                        |> std.Bool.branch rawDefinitions (
                          layers
                          |> std.List.filter (
                            entry: entry.body.kind == "attrs" && (entry.body.value |> std.Attrs.containsKey slotName)
                          )
                        );
                      sourcesOf = list: list |> std.List.filterMap ({ source, ... }: source) |> std.List.unique;
                      provenance =
                        !std.List.isEmpty entries
                        |> std.Bool.thenAttrs (
                          let
                            shallow = std.kernel.definition.splitShallowest entries;
                          in
                          shallow.minLayer.parentDepth > ownDepth
                          |> std.Bool.branch { inherited = sourcesOf shallow.top; } (
                            !std.List.isEmpty shallow.rest
                            |> std.Bool.thenAttrs {
                              ${
                                hasDefinitions && (shallow.top |> std.List.any std.kernel.definition.isResend)
                                |> std.Bool.branch "resent" "overrides"
                              } =
                                sourcesOf (std.kernel.definition.splitShallowest shallow.rest).top;
                            }
                          )
                        );
                      isChild =
                        hasDefinitions
                        && (
                          classifiedBySlot.${slotName}
                          |> std.Option.mapOr false (
                            { resends, ... }:
                            std.List.isEmpty resends
                            || (org.nixos.nix.eval.try slots.${slotName} |> std.Option.mapOr false std.kernel.isObject)
                          )
                        );
                      # Leaf-slot metadata only; child objects carry their own metadata on `child.__metadata`.
                      metadataDefinitions =
                        hasDefinitions && !isChild
                        |> std.Bool.thenList (rawDefinitions |> std.kernel.definition.collectMetadata);
                    in
                    provenance
                    // (isChild |> std.Bool.thenAttrs { child = true; })
                    // (
                      !std.List.isEmpty metadataDefinitions
                      |> std.Bool.thenAttrs {
                        metadata = evaluateMetadata (path ++ [ slotName ]) metadataDefinitions;
                      }
                    );

                  parentSlotInfo =
                    slotName: resolved:
                    let
                      metadataDefinitions =
                        collected.expanded |> std.kernel.slot.definitions slotName |> std.kernel.definition.collectMetadata;
                    in
                    {
                      target = resolved.target |> parentPath path slotName;
                    }
                    // (
                      !std.List.isEmpty metadataDefinitions
                      |> std.Bool.thenAttrs {
                        metadata = evaluateMetadata (path ++ [ slotName ]) metadataDefinitions;
                      }
                    );
                in
                slots
                // parentViews
                // metadata.attach {
                  private = {
                    inherit identity definitions path;
                    root.identity = rootIdentity;
                  };
                  public = evaluateMetadata path (
                    (
                      {
                        std.object = std.kernel.expression.final (
                          std.kernel.expression.atom {
                            inherit path;
                            slots =
                              (allSlotNames |> std.Attrs.fromKeys regularSlotInfo)
                              // (collected.resolvedParents |> std.Attrs.imap parentSlotInfo);
                          }
                        );
                      }
                      |> std.kernel.definition.flatten { }
                    )
                    ++ std.kernel.definition.collectMetadata collected.expanded
                  );
                };

              evaluateObject =
                identity: path: definitions:
                std.Function.fix (
                  self:
                  instantiate {
                    inherit
                      definitions
                      identity
                      path
                      self
                      ;
                  }
                );
            in
            evaluateObject rootIdentity std.Path.root (definition |> std.kernel.definition.flatten { });

          __moduleScope = std.kernel.expression.atom (
            let
              deny = name: throw "self.nix: ambient '${name}' is disabled in modules; use std";
            in
            (
              std.Attrs.keys builtins
              |> std.List.flatMap (name: [
                name
                "__${name}"
              ])
              |> std.List.filter (
                name:
                !std.List.contains name [
                  "true"
                  "false"
                  "null"
                  "throw"
                ]
              )
              |> std.Attrs.fromKeys deny
            )
            // {
              __sub = left: right: left == 0 |> std.Bool.branch (builtins.sub 0 right) (deny "-");
            }
          );

          discover =
            std.callable (
              std.kernel.discover.walkWith {
                entries =
                  directory:
                  org.nixos.nix.Path.readDir directory
                  |> std.Attrs.entries
                  |> std.List.filterMap (
                    { name, value }:
                    std.Attrs.get value {
                      directory = {
                        inherit name;
                        kind = "directory";
                        value = directory + "/${name}";
                      };
                      regular = {
                        inherit name;
                        kind = "file";
                        value = directory + "/${name}";
                      };
                    }
                  );
                load = filePath: builtins.scopedImport std.kernel.__moduleScope.value filePath;
              }
            )
            // {
              parseSelfFile =
                name:
                !std.String.startsWith "." name
                |> std.Bool.thenSome name
                |> std.Option.flatMap (std.String.stripEnd ".nix")
                |> std.Option.flatMap (
                  stem:
                  let
                    parts = stem |> std.String.split ".";
                  in
                  parts
                  |> std.List.enumerate
                  |> std.List.find ({ value, ... }: value == "self")
                  |> std.Option.map ({ index, ... }: parts |> std.List.take index)
                );

              nestPath =
                path: value:
                std.List.isEmpty path
                |> std.Bool.branch value {
                  ${std.List.head' path} = std.kernel.discover.nestPath (std.List.tail' path) value;
                };

              walkWith =
                {
                  entries,
                  load,
                  onDirectory ? _: std.Function.id,
                  onFile ? _: std.Function.id,
                }:
                let
                  walk = std.Function.fix (
                    walk: prefix: directory:
                    entries directory
                    |> std.List.filterMap (
                      {
                        name,
                        kind,
                        value,
                      }:
                      let
                        entryPath = prefix == "" |> std.Bool.branch name "${prefix}/${name}";
                      in
                      !std.String.startsWith "." name
                      |> std.Bool.thenSome kind
                      |> std.Option.flatMap (
                        entryKind:
                        std.Attrs.get entryKind {
                          directory =
                            walk entryPath value
                            |> onDirectory entryPath
                            |> std.Option.map (
                              buildSubtree: root: {
                                ${name} = buildSubtree root;
                              }
                            );
                          file =
                            std.kernel.discover.parseSelfFile name
                            |> std.Option.map (
                              relativePath:
                              let
                                loaded = load value;
                              in
                              root:
                              std.kernel.discover.nestPath relativePath (
                                loaded
                                |> std.Function.applyIfBy builtins.isFunction (std.Function.callWith root)
                                |> onFile entryPath
                              )
                            );
                        }
                        |> std.Option.flatMap std.Function.id
                      )
                    )
                    |> (
                      builders:
                      !std.List.isEmpty builders
                      |> std.Bool.thenSome (
                        root:
                        builders
                        |> std.List.fold std.kernel.expression.empty (
                          acc: build: acc |> std.kernel.expression.merge (build root)
                        )
                      )
                    )
                  ) "";
                in
                directory:
                walk directory |> std.Option.mapOr std.kernel.expression.empty std.kernel.expression.define;
            };
        };
    }
  )
