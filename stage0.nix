directory:
(
  lobby:
  let
    lobby' = lobby (builtins.mapAttrs (key: _: lobby'.${key}) (builtins.functionArgs lobby));
  in
  lobby'.std.kernel.evaluate (
    lobby'.std.kernel.discover directory |> lobby'.std.kernel.expression.merge { stage0- = lobby'; }
  )
)
  (
    { std, org }:
    {
      org.nixos.nix.eval.try =
        value:
        let
          result = builtins.tryEval value;
        in
        result.success |> std.Bool.thenSome result.value;

      std.__builtins = std.kernel.expression.atom builtins;

      std.Function = {
        fix =
          fn:
          let
            fixed = fn fixed;
          in
          fixed;
        id = value: value;
        const = value: _: value;
        callWith = scope: fn: fn (scope |> std.Attrs.intersect (builtins.functionArgs fn));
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
        mapOr =
          default: fn: option:
          ((option ? __tag) && option.__tag == "std.Option.Some")
          |> std.Bool.branch (fn option.__value) default;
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
        fold =
          init: fn: list:
          builtins.seq init (builtins.foldl' fn init list);
        filterMap = fn: std.List.flatMap (item: fn item |> std.Option.toList);
        partition =
          pred: list:
          let
            split = builtins.partition pred list;
          in
          {
            matched = split.right;
            rest = split.wrong;
          };
        unique = std.List.fold [ ] (acc: item: if std.List.contains item acc then acc else acc ++ [ item ]);
        minBy =
          lt: list:
          if std.List.isEmpty list then
            std.Option.None
          else
            std.Option.Some (
              std.List.tail' list
              |> std.List.fold (std.List.head' list) (best: item: if lt item best then item else best)
            );
        min = std.List.minBy (left: right: left < right);
        take = count: list: builtins.genList (index: builtins.elemAt list index) count;
        enumerate =
          list:
          builtins.genList (index: {
            inherit index;
            value = builtins.elemAt list index;
          }) (std.List.length list);
        find =
          pred: list:
          let
            length = std.List.length list;
            step =
              index:
              if index >= length then
                std.Option.None
              else
                let
                  item = builtins.elemAt list index;
                in
                if pred item then std.Option.Some item else step (index + 1);
          in
          step 0;
      };

      std.Attrs = {
        keys = builtins.attrNames;
        values = builtins.attrValues;
        fromEntries = builtins.listToAttrs;
        map = fn: builtins.mapAttrs (_: fn);
        imap = builtins.mapAttrs;
        containsKey = key: attrs: attrs ? ${key};
        get = key: attrs: (attrs ? ${key}) |> std.Bool.thenSome attrs.${key};
        fromKeys =
          fn: keys:
          keys
          |> std.List.map (name: {
            inherit name;
            value = fn name;
          })
          |> std.Attrs.fromEntries;
        entries =
          attrs: attrs |> builtins.mapAttrs (name: value: { inherit name value; }) |> std.Attrs.values;
        select =
          keys: attrs:
          keys
          |> std.List.filterMap (
            key:
            attrs
            |> std.Attrs.get key
            |> std.Option.map (value: {
              name = key;
              inherit value;
            })
          )
          |> std.Attrs.fromEntries;
        intersect = mask: std.Attrs.select (mask |> std.Attrs.keys);
      };

      std.String = {
        join = builtins.concatStringsSep;
        length = builtins.stringLength;
        startsWith = prefix: text: builtins.substring 0 (std.String.length prefix) text == prefix;
        endsWith =
          suffix: text:
          let
            textLength = std.String.length text;
            suffixLength = std.String.length suffix;
          in
          textLength >= suffixLength
          && builtins.substring (textLength - suffixLength) suffixLength text == suffix;
        stripEnd =
          suffix: text:
          let
            textLength = std.String.length text;
            suffixLength = std.String.length suffix;
          in
          (
            textLength >= suffixLength
            && builtins.substring (textLength - suffixLength) suffixLength text == suffix
          )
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
            chars =
              text: builtins.genList (index: builtins.substring index 1 text) (builtins.stringLength text);
            escapeRegex =
              text:
              chars text
              |> std.List.map (char: if std.List.contains char special then "\\${char}" else char)
              |> std.String.join "";
          in
          separator: text:
          (separator == "")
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
                (candidate == challenge)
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
                result: builtins.isAttrs result && (result ? response) && result.response == response
              )
              |> std.Option.map ({ payload, ... }: payload)
            ) std.Option.None;
        }
      );

      std.kernel =
        let
          mirrorSeal = std.Seal {
            label = "STOP! Do not manually inspect me! Feed me to std.debug.inspect";
            error = "std.kernel: sealed mirror";
          };

          unsealMirror = value: value |> std.Attrs.get "__mirror" |> std.Option.flatMap mirrorSeal.unseal;
        in
        {
          expression = {
            make = kind: fields: fields // { __self = kind; };
            is = std.Attrs.containsKey "__self";
            empty = std.kernel.expression.make "empty" { };
            object =
              fn:
              if (fn ? __self) && fn.__self == "object" then
                fn
              else
                std.kernel.expression.make "object" { inherit fn; };
            module =
              fn:
              if (fn ? __self) && fn.__self == "module" then
                fn
              else
                std.kernel.expression.make "module" { inherit fn; };
            merge =
              right: left:
              std.kernel.expression.make "merge" {
                fst = left;
                snd = right;
              };
            resend = fn: std.kernel.expression.make "resend" { inherit fn; };
            atom = value: std.kernel.expression.make "atom" { inherit value; };
            metadata = metadata: value: std.kernel.expression.make "metadata" { inherit metadata value; };
          };

          implicitAtoms = {
            evaluated = std.kernel.isObject;
            tag = std.Attrs.containsKey "__tag";
            derivation = attrs: builtins.isAttrs attrs && (attrs ? type) && attrs.type == "derivation";
          };

          isObject = value: unsealMirror value |> std.Option.mapOr false (std.Function.const true);
          isAtom = value: std.kernel.implicitAtoms |> std.Attrs.values |> std.List.any (pred: pred value);

          slot = {
            isParent = std.String.endsWith "-";
            isInternal = std.String.startsWith "__";
            isRegular = name: !std.kernel.slot.isParent name && !std.kernel.slot.isInternal name;
            isDefined = name: !std.kernel.slot.isParent name && name != "__mirror";
            renderPath = path: "." + (path |> std.String.join ".");

            names =
              layers:
              layers
              |> std.List.filterMap (
                { body, ... }: (body.kind == "attrs") |> std.Bool.thenSome (body.value |> std.Attrs.keys)
              )
              |> std.List.flatten
              |> std.List.unique;

            definitions =
              slotName: layers:
              layers
              |> std.List.filterMap (
                entry:
                if entry.body.kind == "attrs" then
                  entry.body.value
                  |> std.Attrs.get slotName
                  |> std.Option.map (
                    std.kernel.definition.flatten {
                      inherit (entry) parentDepth source;
                    }
                  )
                else
                  std.Option.None
              )
              |> std.List.flatten;
          };

          definition = {
            body = {
              attrs = value: {
                kind = "attrs";
                inherit value;
              };
              object = fn: {
                kind = "object";
                inherit fn;
              };
              module = fn: {
                kind = "module";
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

            isObject = { body, ... }: body.kind == "attrs" || body.kind == "object" || body.kind == "module";
            isResend = { body, ... }: body.kind == "resend";

            lessDepth = left: right: left.parentDepth < right.parentDepth;
            sameDepth = left: right: left.parentDepth == right.parentDepth;

            splitShallowest =
              entries:
              let
                minLayer = entries |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                split = entries |> std.List.partition (std.kernel.definition.sameDepth minLayer);
              in
              {
                inherit minLayer;
                top = split.matched;
                rest = split.rest;
              };

            # Classifies a slot's definitions: if all non-resend definitions at the shallowest depth are objects,
            # returns `Some { objectDefinitions; resends; }` (shadowing any deeper non-object definitions).
            classifyObject =
              definitions:
              let
                split = definitions |> std.List.partition std.kernel.definition.isResend;
                resends = split.matched;
                nonResends = split.rest;
              in
              if std.List.isEmpty nonResends then
                std.Option.None
              else
                let
                  shallow = std.kernel.definition.splitShallowest nonResends;
                in
                if shallow.top |> std.List.all std.kernel.definition.isObject then
                  let
                    nonObjects = nonResends |> std.List.filter (entry: !std.kernel.definition.isObject entry);
                    objectDefinitions =
                      if std.List.isEmpty nonObjects then
                        nonResends
                      else
                        let
                          barrier = nonObjects |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                        in
                        nonResends
                        |> std.List.filter (
                          entry: std.kernel.definition.isObject entry && std.kernel.definition.lessDepth entry barrier
                        );
                  in
                  std.Option.Some { inherit objectDefinitions resends; }
                else
                  std.Option.None;

            collectMetadata = definitions: definitions |> std.List.flatMap ({ metadata, ... }: metadata);

            attachMetadata =
              extraMetadata: entries:
              if std.List.isEmpty extraMetadata || std.List.isEmpty entries then
                entries
              else
                let
                  first = std.List.head' entries;
                  rest = std.List.tail' entries;
                in
                [ (first // { metadata = extraMetadata ++ first.metadata; }) ] ++ rest;

            flatten =
              {
                parentDepth ? 0,
                metadata ? std.List.empty,
                source ? std.Option.None,
              }:
              value:
              let
                entry = body: {
                  inherit
                    parentDepth
                    metadata
                    source
                    body
                    ;
                };
              in
              if !std.kernel.expression.is value then
                [
                  (entry (
                    if builtins.isAttrs value && !std.kernel.isAtom value then
                      std.kernel.definition.body.attrs value
                    else
                      std.kernel.definition.body.atom value
                  ))
                ]
              else
                std.Attrs.get value.__self {
                  empty = std.List.empty;
                  object = [ (entry (std.kernel.definition.body.object value.fn)) ];
                  module = [ (entry (std.kernel.definition.body.module value.fn)) ];
                  resend = [ (entry (std.kernel.definition.body.resend value.fn)) ];
                  atom =
                    let
                      unwrap = inner: if (inner ? __self) && inner.__self == "atom" then unwrap inner.value else inner;
                    in
                    [ (entry (std.kernel.definition.body.atom (unwrap value.value))) ];
                  merge =
                    let
                      next = {
                        inherit parentDepth source;
                      };
                    in
                    (
                      (value.fst |> std.kernel.definition.flatten next)
                      ++ (value.snd |> std.kernel.definition.flatten next)
                    )
                    |> std.kernel.definition.attachMetadata metadata;
                  metadata =
                    let
                      addedMetadata = value.metadata |> std.kernel.definition.flatten { inherit parentDepth source; };
                    in
                    value.value
                    |> std.kernel.definition.flatten {
                      inherit parentDepth source;
                      metadata = metadata ++ addedMetadata;
                    };
                }
                |> std.Option.expect' "std.kernel.definition.flatten: unknown __self kind '${toString value.__self}'";

            ofParent =
              resolved:
              unsealMirror resolved.target
              |> std.Option.mapOr (resolved.target |> std.kernel.definition.flatten { }) (
                { definitions, ... }: definitions
              );

            resolveWith =
              path: definitions:
              let
                step =
                  remaining:
                  if std.List.isEmpty remaining then
                    std.Option.None
                  else
                    let
                      shallow = std.kernel.definition.splitShallowest remaining;
                    in
                    if std.List.length shallow.top > 1 then
                      throw (
                        "std.kernel: ambiguous slot ${std.kernel.slot.renderPath path}: ${toString (std.List.length shallow.top)} definitions "
                        + "at depth ${toString shallow.minLayer.parentDepth}; "
                        + "disambiguate by overriding on the child"
                      )
                    else
                      let
                        winner = std.List.head' shallow.top;
                      in
                      if winner.body.kind == "resend" then
                        step shallow.rest
                        |> std.Option.expect' "std.kernel: resend used on ${std.kernel.slot.renderPath path} with no earlier definition"
                        |> (
                          { value, ... }:
                          std.Option.Some {
                            value = winner.body.fn value;
                            inherit (winner) parentDepth;
                          }
                        )
                      else
                        std.Option.Some {
                          value =
                            if winner.body.kind == "object" then
                              std.kernel.expression.object winner.body.fn
                            else if winner.body.kind == "module" then
                              std.kernel.expression.module winner.body.fn
                            else
                              winner.body.value;
                          inherit (winner) parentDepth;
                        };
              in
              step definitions;

            resolve =
              path: definitions:
              std.kernel.definition.resolveWith path definitions
              |> std.Option.mapOr std.kernel.expression.empty ({ value, ... }: value);
          };

          runtime = {
            expandModule =
              root: entry:
              if entry.body.kind == "module" then
                entry.body.fn
                |> std.Function.callWith (root |> std.Option.unwrapOr { })
                |> std.kernel.definition.flatten {
                  inherit (entry) parentDepth metadata source;
                }
              else
                [ entry ];

            collectLayers =
              {
                self,
                root,
                path,
              }:
              definitions:
              let
                expand = std.List.flatMap (
                  entry:
                  if entry.body.kind == "module" then
                    std.kernel.runtime.expandModule root entry |> expand
                  else if entry.body.kind == "object" then
                    entry.body.fn self
                    |> std.kernel.definition.flatten {
                      inherit (entry) parentDepth source;
                    }
                    |> expand
                    |> std.kernel.definition.attachMetadata entry.metadata
                  else
                    [ entry ]
                );

                # Self 3.0 diamond rule: walk the parent DAG and deduplicate visits to the same evaluated
                # ancestor object (by per-object identity token), keeping its deepest topological depth so
                # descendants always override their ancestors.
                collectTree =
                  baseParentDepth: currentDefinitions:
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
                        |> std.kernel.definition.resolveWith (path ++ [ slotName ])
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
                          resolved = value;
                          childParentDepth = baseParentDepth + resolved.parentDepth + 1;
                          targetMirror = unsealMirror resolved.target;
                          childIdentity = targetMirror |> std.Option.map ({ identity, ... }: identity);
                          parentSource =
                            targetMirror
                            |> std.Option.flatMap (
                              { path, ... }: (!std.List.isEmpty path) |> std.Bool.thenSome (std.kernel.slot.renderPath path)
                            )
                            |> std.Option.unwrapOr name;
                          subtree = collectTree childParentDepth (std.kernel.definition.ofParent resolved);
                          nodeOwnDepth =
                            subtree.expanded
                            |> std.List.map ({ parentDepth, ... }: parentDepth)
                            |> std.List.min
                            |> std.Option.unwrapOr 0;
                        in
                        [
                          {
                            identity = childIdentity;
                            parentDepth = childParentDepth;
                            ownDepth = nodeOwnDepth;
                            source = parentSource;
                            entries = subtree.expanded;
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
                  if node.identity == std.Option.None then
                    acc ++ [ node ]
                  else if acc |> std.List.any (existing: existing.identity == node.identity) then
                    acc
                    |> std.List.map (
                      existing:
                      if existing.identity == node.identity && existing.parentDepth < node.parentDepth then
                        node
                      else
                        existing
                    )
                  else
                    acc ++ [ node ]
                );

                tree = collectTree 0 definitions;
                parentLayers =
                  tree.parentNodes
                  |> deduplicateParents
                  |> std.List.flatMap (
                    node:
                    node.entries
                    |> std.List.map (
                      entry:
                      entry
                      // {
                        parentDepth = entry.parentDepth + node.parentDepth;
                        source = std.Option.Some (
                          if entry.parentDepth == node.ownDepth then
                            node.source
                          else
                            entry.source |> std.Option.unwrapOr node.source
                        );
                      }
                    )
                  );
              in
              {
                inherit (tree) expanded resolvedParents;
                layers = tree.expanded ++ parentLayers;
              };

            instantiate =
              {
                self,
                root,
                path,
                identity,
                definitions,
              }:
              let
                boundDefinitions = definitions |> std.List.flatMap (std.kernel.runtime.expandModule root);
                collected = boundDefinitions |> std.kernel.runtime.collectLayers { inherit path root self; };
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
                        childObject = std.kernel.runtime.evaluateObject {
                          inherit root;
                          path = slotPath;
                          definitions = objectDefinitions;
                        };
                      in
                      if std.List.isEmpty resends then
                        childObject
                      else
                        let
                          minObject =
                            objectDefinitions |> std.List.minBy std.kernel.definition.lessDepth |> std.Option.unwrap';
                          baseNode = {
                            inherit (minObject) parentDepth source;
                            metadata = std.List.empty;
                            body = std.kernel.definition.body.atom childObject;
                          };
                        in
                        std.kernel.definition.resolve slotPath ([ baseNode ] ++ resends)
                    )
                  );

                parentViews =
                  collected.resolvedParents
                  |> std.Attrs.map (
                    resolved:
                    std.kernel.runtime.instantiate {
                      inherit path root self;
                      identity =
                        unsealMirror resolved.target |> std.Option.mapOr { __id = _: null; } ({ identity, ... }: identity);
                      definitions = std.kernel.definition.ofParent resolved;
                    }
                  );

                ownDepth =
                  collected.expanded
                  |> std.List.map ({ parentDepth, ... }: parentDepth)
                  |> std.List.min
                  |> std.Option.unwrapOr 0;

                evaluateMetadata =
                  metadataPath: metadataDefinitions:
                  std.kernel.runtime.evaluateObject {
                    inherit root;
                    path = metadataPath;
                    definitions = metadataDefinitions;
                  };

                regularSlotInfo =
                  slotName:
                  let
                    rawDefinitions = definitionsBySlot.${slotName};
                    hasDefinitions =
                      org.nixos.nix.eval.try (std.List.length rawDefinitions)
                      |> std.Option.mapOr false (std.Function.const true);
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
                      if std.List.isEmpty entries then
                        { }
                      else
                        let
                          shallow = std.kernel.definition.splitShallowest entries;
                        in
                        if shallow.minLayer.parentDepth > ownDepth then
                          { inherited = sourcesOf shallow.top; }
                        else if std.List.isEmpty shallow.rest then
                          { }
                        else
                          let
                            next = std.kernel.definition.splitShallowest shallow.rest;
                            from = sourcesOf next.top;
                          in
                          if hasDefinitions && (shallow.top |> std.List.any std.kernel.definition.isResend) then
                            { resent = from; }
                          else
                            { overrides = from; };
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
                    # Leaf-slot metadata only; child objects carry their own metadata on `child.__mirror`.
                    metadataDefinitions =
                      if hasDefinitions && !isChild then
                        rawDefinitions |> std.kernel.definition.collectMetadata
                      else
                        std.List.empty;
                  in
                  provenance
                  // (isChild |> std.Bool.thenAttrs { child = true; })
                  // (
                    (!std.List.isEmpty metadataDefinitions)
                    |> std.Bool.thenAttrs {
                      metadata = evaluateMetadata (
                        path
                        ++ [
                          slotName
                          "__metadata"
                        ]
                      ) metadataDefinitions;
                    }
                  );

                parentSlotInfo =
                  slotName: resolved:
                  let
                    targetPath =
                      unsealMirror resolved.target
                      |> std.Option.flatMap (
                        { path, ... }: (!std.List.isEmpty path) |> std.Bool.thenSome (std.kernel.slot.renderPath path)
                      );
                    metadataDefinitions =
                      collected.expanded |> std.kernel.slot.definitions slotName |> std.kernel.definition.collectMetadata;
                  in
                  (
                    targetPath
                    |> std.Option.mapOr { } (target: {
                      inherit target;
                    })
                  )
                  // (
                    (!std.List.isEmpty metadataDefinitions)
                    |> std.Bool.thenAttrs {
                      metadata = evaluateMetadata (
                        path
                        ++ [
                          slotName
                          "__metadata"
                        ]
                      ) metadataDefinitions;
                    }
                  );

                mirror = {
                  inherit identity path;
                  definitions = boundDefinitions;
                  metadata = evaluateMetadata (path ++ [ "__metadata" ]) (
                    std.kernel.definition.collectMetadata collected.expanded
                  );
                  slots =
                    (allSlotNames |> std.Attrs.fromKeys regularSlotInfo)
                    // (collected.resolvedParents |> std.Attrs.imap parentSlotInfo);
                };
              in
              slots // parentViews // { __mirror = mirrorSeal.seal mirror; };

            evaluateObject =
              {
                definitions,
                path ? std.List.empty,
                root ? std.Option.None,
              }:
              let
                identity = {
                  __id = _: null;
                };
              in
              std.Function.fix (
                self:
                std.kernel.runtime.instantiate {
                  inherit
                    definitions
                    identity
                    path
                    self
                    ;
                  root = if std.List.isEmpty path then std.Option.Some self else root;
                }
              );
          };

          mirrorOf =
            value:
            unsealMirror value
            |> std.Option.map (mirror: {
              inherit (mirror) metadata slots;
            });

          mirrorOf' =
            value: std.kernel.mirrorOf value |> std.Option.expect' "std.kernel.mirrorOf': expected an object";

          evaluate =
            definition:
            std.kernel.runtime.evaluateObject {
              definitions = definition |> std.kernel.definition.flatten { };
            };

          moduleScope = std.kernel.expression.atom (
            let
              allow = [
                "true"
                "false"
                "null"
                "throw"
              ];
              deny = name: throw "self.nix: ambient '${name}' is disabled in modules; use std";
              denied =
                builtins.attrNames builtins
                |> std.List.flatMap (
                  name:
                  (
                    !(std.List.contains name allow)
                    |> std.Bool.branch [
                      {
                        inherit name;
                        value = deny name;
                      }
                    ] std.List.empty
                  )
                  ++ [
                    {
                      name = "__${name}";
                      value = deny "__${name}";
                    }
                  ]
                )
                |> std.Attrs.fromEntries;
            in
            denied
            // {
              __sub = left: right: (left == 0) |> std.Bool.branch (builtins.sub 0 right) (deny "-");
            }
          );

          discover =
            std.callable (
              std.kernel.discover.walkWith {
                entries =
                  directory:
                  builtins.readDir directory
                  |> std.Attrs.entries
                  |> std.List.filterMap (
                    { name, value }:
                    if value == "directory" then
                      std.Option.Some {
                        inherit name;
                        kind = "directory";
                        value = directory + "/${name}";
                      }
                    else if value == "regular" then
                      std.Option.Some {
                        inherit name;
                        kind = "file";
                        value = directory + "/${name}";
                      }
                    else
                      std.Option.None
                  );
                load = filePath: builtins.scopedImport std.kernel.moduleScope.value filePath;
              }
            )
            // {
              parseSelfFile =
                name:
                if std.String.startsWith "." name then
                  std.Option.None
                else
                  name
                  |> std.String.stripEnd ".nix"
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
                if std.List.isEmpty path then
                  value
                else
                  { ${std.List.head' path} = std.kernel.discover.nestPath (std.List.tail' path) value; };

              walkWith =
                {
                  entries,
                  load,
                  onDirectory ? (_: std.Function.id),
                  onFile ? (_: std.Function.id),
                }:
                let
                  wrapModule = raw: if builtins.isFunction raw then std.kernel.expression.module raw else raw;

                  walk =
                    prefix: directory:
                    let
                      definitions =
                        entries directory
                        |> std.List.filterMap (
                          {
                            name,
                            kind,
                            value,
                          }:
                          let
                            entryPath = if prefix == "" then name else "${prefix}/${name}";
                          in
                          if std.String.startsWith "." name then
                            std.Option.None
                          else if kind == "directory" then
                            walk entryPath value
                            |> onDirectory entryPath
                            |> std.Option.map (subtree: {
                              ${name} = subtree;
                            })
                          else if kind == "file" then
                            std.kernel.discover.parseSelfFile name
                            |> std.Option.map (
                              relativePath:
                              std.kernel.discover.nestPath relativePath (wrapModule (load value) |> onFile entryPath)
                            )
                          else
                            std.Option.None
                        );
                    in
                    if std.List.isEmpty definitions then
                      std.Option.None
                    else
                      std.Option.Some (
                        definitions
                        |> std.List.fold std.kernel.expression.empty (acc: item: acc |> std.kernel.expression.merge item)
                      );
                in
                directory: walk "" directory |> std.Option.unwrapOr std.kernel.expression.empty;
            };
        };
    }
  )
