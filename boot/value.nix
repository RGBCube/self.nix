{ std, ... }:
let
  # Private bootstrap helpers: avoid `Type` <-> `Option` mutual recursion.
  hasAnd =
    name: pred: attrs:
    (attrs |> std.Attrs.containsKey name) && pred attrs.${name};

  isSome = opt: opt |> hasAnd "__tag__" (std.cmp.eq "std.Option.Some");
  optValue = opt: opt.__value__;

  isLattice = value: value |> hasAnd "__lattice__" (l: l |> hasAnd "kind" builtins.isString);

  isCallable = value: builtins.isFunction value || (value |> hasAnd "__functor" builtins.isFunction);

  mkLattice = __lattice__: { inherit __lattice__; };

  # Strict value equality preserving Nix `Int` vs `Float` distinction (`1 != 1.0`, matching CUE).
  sameScalar = a: b: builtins.typeOf a == builtins.typeOf b && a == b;

  basicKindOf =
    value:
    if builtins.isNull value then
      std.Option.Some "null"
    else if builtins.isBool value then
      std.Option.Some "bool"
    else if builtins.isInt value then
      std.Option.Some "int"
    else if builtins.isFloat value then
      std.Option.Some "float"
    else if builtins.isString value then
      std.Option.Some "string"
    else if builtins.isPath value then
      std.Option.Some "path"
    else if builtins.isFunction value then
      std.Option.Some "function"
    else
      std.Option.None;

  boundDomainOf =
    op: value:
    if op == "match" || op == "notMatch" then
      "string"
    else if builtins.isInt value || builtins.isFloat value then
      "number"
    else if builtins.isString value then
      "string"
    else if builtins.isBool value then
      "bool"
    else if builtins.isNull value then
      "null"
    else
      builtins.typeOf value;

  domainBasicKinds =
    domain:
    if domain == "number" then
      [
        "int"
        "float"
      ]
    else
      [ domain ];

  boundMatches =
    op: rhs: lhs:
    let
      dom = boundDomainOf op rhs;
    in
    if op == "match" then
      builtins.isString lhs && builtins.match rhs lhs != null
    else if op == "notMatch" then
      builtins.isString lhs && builtins.match rhs lhs == null
    else if boundDomainOf "ne" lhs != dom then
      false
    else if op == "lt" then
      lhs < rhs
    else if op == "lte" then
      lhs <= rhs
    else if op == "gt" then
      lhs > rhs
    else if op == "gte" then
      lhs >= rhs
    else if op == "ne" then
      lhs != rhs
    else
      false;

  isConcrete =
    value:
    if isLattice value then
      false
    else if
      (value |> std.Attrs.containsKey "__tag__") && (value |> std.Attrs.containsKey "__value__")
    then
      isConcrete value.__value__
    else if value |> std.Attrs.containsKey "__tag__" then
      true
    else if builtins.isList value then
      value |> std.List.all isConcrete
    else if builtins.isAttrs value then
      if std.Attrs.isDerivation value then
        true
      else
        std.kernel.keysOf value |> std.List.all (name: isConcrete value.${name})
    else
      true;

  nodeOf =
    value:
    if isLattice value then
      value.__lattice__
    else if
      (value |> std.Attrs.containsKey "__tag__") && (value |> std.Attrs.containsKey "__value__")
    then
      {
        kind = "data";
        name = value.__tag__;
        inner = value.__value__;
      }
    else if
      builtins.isAttrs value
      && !(value |> std.Attrs.containsKey "__tag__")
      && !std.Attrs.isDerivation value
    then
      {
        kind = "struct";
        fields = std.kernel.keysOf value |> std.Attrs.fromKeys (name: value.${name});
        optional = { };
        rest = std.Option.None;
      }
    else if builtins.isList value then
      {
        kind = "list";
        elems = value;
        tail = std.Option.None;
      }
    else
      {
        kind = "singleton";
        inherit value;
      };

  describeBasicKind =
    k:
    if k == "null" then
      "null"
    else if k == "bool" then
      "std.Bool"
    else if k == "int" then
      "std.Int"
    else if k == "float" then
      "std.Float"
    else if k == "string" then
      "std.String"
    else if k == "path" then
      "std.Path"
    else if k == "function" then
      "std.Function"
    else
      k;

  describeBoundOp =
    op:
    if op == "lt" then
      "<"
    else if op == "lte" then
      "<="
    else if op == "gt" then
      ">"
    else if op == "gte" then
      ">="
    else if op == "ne" then
      "!="
    else if op == "match" then
      "=~"
    else if op == "notMatch" then
      "!~"
    else
      op;

  describeValue =
    value:
    if
      builtins.isInt value
      || builtins.isFloat value
      || builtins.isBool value
      || builtins.isString value
      || builtins.isNull value
    then
      builtins.toJSON value
    else if builtins.isPath value then
      toString value
    else if builtins.isFunction value then
      let
        args = builtins.functionArgs value;
      in
      if std.Attrs.isEmpty args then
        "<lambda>"
      else
        "<lambda { ${
          args
          |> std.Attrs.entries
          |> std.List.map ({ name, value }: "${name}${value |> std.Bool.thenString "?"}")
          |> std.String.join ", "
        } }>"
    else if isLattice value then
      describeNode value.__lattice__
    else if value |> hasAnd "__tag__" builtins.isString then
      if value |> std.Attrs.containsKey "__value__" then
        "${value.__tag__}<${describeValue value.__value__}>"
      else
        value.__tag__
    else if std.kernel.isEvaluated value then
      std.pathOf value
    else if std.Attrs.isDerivation value then
      "<derivation ${value |> std.Attrs.get "name" |> std.Option.unwrapOr "unnamed"}>"
    else if builtins.isList value then
      "[ ${value |> std.List.map describeValue |> std.String.join ", "} ]"
    else if builtins.isAttrs value then
      "{ ${
        value
        |> std.Attrs.entries
        |> std.List.map ({ name, value }: "${name} = ${describeValue value}")
        |> std.String.join "; "
      } }"
    else
      "<value>";

  describeNode =
    node:
    if node.kind == "never" then
      "std.Never"
    else if node.kind == "any" then
      "std.Any"
    else if node.kind == "callable" then
      "std.Callable"
    else if node.kind == "basic" then
      if
        std.List.length node.kinds == 2
        && (node.kinds |> std.List.contains "int")
        && (node.kinds |> std.List.contains "float")
      then
        "std.Number"
      else
        node.kinds |> std.List.map describeBasicKind |> std.String.join " | "
    else if node.kind == "singleton" then
      describeValue node.value
    else if node.kind == "bound" then
      "${describeBoundOp node.op}${describeValue node.value}"
    else if node.kind == "refine" || node.kind == "named" then
      node.name
    else if node.kind == "data" then
      "${node.name}<${describeNode (nodeOf node.inner)}>"
    else if node.kind == "list" then
      if std.List.isEmpty node.elems && isSome node.tail then
        "std.List<${describeNode (nodeOf (optValue node.tail))}>"
      else
        let
          parts =
            (node.elems |> std.List.map (e: describeNode (nodeOf e)))
            ++ (if isSome node.tail then [ "...${describeNode (nodeOf (optValue node.tail))}" ] else [ ]);
        in
        "[ ${parts |> std.String.join ", "} ]"
    else if node.kind == "struct" then
      if std.Attrs.isEmpty node.fields && std.Attrs.isEmpty node.optional && isSome node.rest then
        "std.Attrs<${describeNode (nodeOf (optValue node.rest))}>"
      else
        let
          reqParts =
            node.fields
            |> std.Attrs.entries
            |> std.List.map ({ name, value }: "${name}: ${describeNode (nodeOf value)}");
          optParts =
            node.optional
            |> std.Attrs.entries
            |> std.List.map ({ name, value }: "${name}?: ${describeNode (nodeOf value)}");
          restPart =
            if isSome node.rest then
              let
                r = nodeOf (optValue node.rest);
              in
              [ (if r.kind == "any" then "..." else "...${describeNode r}") ]
            else
              [ ];
        in
        "{ ${(reqParts ++ optParts ++ restPart) |> std.String.join "; "} }"
    else if node.kind == "and" then
      node.items |> std.List.map (x: describeNode (nodeOf x)) |> std.String.join " & "
    else if node.kind == "or" then
      node.items |> std.List.map (x: describeNode (nodeOf x)) |> std.String.join " | "
    else
      "<type>";

  # Bound subsumption: does bound `a` imply bound `b` (`a ⊑ b`)?
  # Matches CUE `internal/core/subsume/value.go:bound`.
  subBound =
    a: b:
    if boundDomainOf a.op a.value != boundDomainOf b.op b.value then
      false
    else if b.op == "gt" then
      (a.op == "gte" && b.value < a.value) || (a.op == "gt" && b.value <= a.value)
    else if b.op == "gte" then
      (a.op == "gt" || a.op == "gte") && b.value <= a.value
    else if b.op == "lt" then
      (a.op == "lte" && b.value > a.value) || (a.op == "lt" && b.value >= a.value)
    else if b.op == "lte" then
      (a.op == "lt" || a.op == "lte") && b.value >= a.value
    else if b.op == "ne" then
      (a.op == "ne" && a.value == b.value)
      || (a.op == "gte" && b.value < a.value)
      || (a.op == "gt" && b.value <= a.value)
      || (a.op == "lt" && b.value >= a.value)
      || (a.op == "lte" && b.value > a.value)
    else if b.op == "match" || b.op == "notMatch" then
      a.op == b.op && a.value == b.value
    else
      false;

  # Subsumption: `sub seen a b` checks `a ⊑ b` (a is more specific than / an instance of b).
  sub =
    seen: rawA: rawB:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
    in
    if b.kind == "any" || a.kind == "never" then
      true
    else if b.kind == "callable" then
      isCallable rawA || (a.kind == "basic" && a.kinds == [ "function" ]) || a.kind == "callable"
    else if a.kind == "named" && b.kind == "named" then
      let
        pair = "${a.name}<=${b.name}";
      in
      a.name == b.name || (seen |> std.List.contains pair) || sub (seen ++ [ pair ]) a.inner b.inner
    else if a.kind == "named" then
      sub seen a.inner rawB
    else if b.kind == "named" then
      sub seen rawA b.inner
    else if a.kind == "or" then
      a.items |> std.List.all (item: sub seen item rawB)
    else if b.kind == "and" then
      b.items |> std.List.all (item: sub seen rawA item)
    else if b.kind == "never" then
      false
    else if b.kind == "or" then
      b.items |> std.List.any (item: sub seen rawA item)
    else if a.kind == "and" then
      if b.kind == "refine" then
        (a.items |> std.List.any (item: sub seen item rawB))
        || (isConcrete rawA && sub seen rawA b.super && b.pred rawA)
      else
        a.items |> std.List.any (item: sub seen item rawB)
    else if b.kind == "singleton" then
      if a.kind == "singleton" then
        sameScalar a.value b.value
      else
        !isLattice rawA && sameScalar rawA b.value && isConcrete rawA
    else if a.kind == "singleton" then
      if b.kind == "basic" then
        let
          k = basicKindOf a.value;
        in
        isSome k && (b.kinds |> std.List.contains (optValue k))
      else if b.kind == "bound" then
        boundMatches b.op b.value a.value
      else if b.kind == "refine" then
        sub seen rawA b.super && b.pred a.value
      else if b.kind == "data" then
        (a.value |> hasAnd "__tag__" (std.cmp.eq b.name))
        && (a.value |> hasAnd "__value__" (v: sub seen v b.inner))
      else
        false
    else if a.kind == "basic" && b.kind == "basic" then
      a.kinds |> std.List.all (k: b.kinds |> std.List.contains k)
    else if a.kind == "bound" && b.kind == "basic" then
      domainBasicKinds (boundDomainOf a.op a.value) |> std.List.all (k: b.kinds |> std.List.contains k)
    else if a.kind == "bound" && b.kind == "bound" then
      subBound a b
    else if a.kind == "refine" && b.kind == "refine" then
      a.name == b.name || sub seen a.super rawB
    else if a.kind == "refine" then
      sub seen a.super rawB
    else if b.kind == "refine" then
      isConcrete rawA && sub seen rawA b.super && b.pred rawA
    else if a.kind == "data" && b.kind == "data" then
      a.name == b.name && sub seen a.inner b.inner
    else if a.kind == "list" && b.kind == "list" then
      let
        lenA = std.List.length a.elems;
        lenB = std.List.length b.elems;
      in
      if lenB > lenA then
        false
      else if !isSome b.tail && (isSome a.tail || lenA > lenB) then
        false
      else
        let
          prefixOk =
            std.List.generate (i: sub seen (builtins.elemAt a.elems i) (builtins.elemAt b.elems i)) lenB
            |> std.List.all std.Function.id;
          extraCount = lenA - lenB;
          extraOk =
            if extraCount == 0 then
              true
            else
              let
                bTail = optValue b.tail;
              in
              std.List.generate (i: sub seen (builtins.elemAt a.elems (lenB + i)) bTail) extraCount
              |> std.List.all std.Function.id;
          tailOk =
            if !isSome a.tail then true else isSome b.tail && sub seen (optValue a.tail) (optValue b.tail);
        in
        prefixOk && extraOk && tailOk
    else if a.kind == "struct" && b.kind == "struct" then
      let
        reqOk =
          b.fields |> std.Attrs.keys |> std.List.all (k: a.fields |> hasAnd k (v: sub seen v b.fields.${k}));
        optOk =
          b.optional
          |> std.Attrs.keys
          |> std.List.all (
            k:
            let
              target = b.optional.${k};
            in
            if (nodeOf target).kind == "any" then
              true
            else if a.fields |> std.Attrs.containsKey k then
              sub seen a.fields.${k} target
            else if a.optional |> std.Attrs.containsKey k then
              sub seen a.optional.${k} target
            else if isSome a.rest then
              sub seen (optValue a.rest) target
            else
              true
          );
        extraReqOk =
          a.fields
          |> std.Attrs.keys
          |> std.List.filter (
            k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
          )
          |> std.List.all (k: isSome b.rest && sub seen a.fields.${k} (optValue b.rest));
        extraOptOk =
          a.optional
          |> std.Attrs.keys
          |> std.List.filter (
            k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
          )
          |> std.List.all (k: isSome b.rest && sub seen a.optional.${k} (optValue b.rest));
        restOk =
          if !isSome a.rest then true else isSome b.rest && sub seen (optValue a.rest) (optValue b.rest);
      in
      reqOk && optOk && extraReqOk && extraOptOk && restOk
    else
      false;

  neverNode = mkLattice { kind = "never"; };
  anyNode = mkLattice { kind = "any"; };

  isNeverNode = x: (nodeOf x).kind == "never";

  # Simplify a pair of bounds during unification (CUE `internal/core/adt/simplify.go:SimplifyBounds`).
  # Returns Option (Either Never or a single simplified bound); None means keep both bounds.
  simplifyBoundPair =
    a: b:
    let
      domA = boundDomainOf a.op a.value;
      domB = boundDomainOf b.op b.value;
      isLower = op: op == "gt" || op == "gte";
      isUpper = op: op == "lt" || op == "lte";
      checkOpposite =
        lo: hi:
        if hi.value < lo.value then
          std.Option.Some neverNode
        else if hi.value == lo.value then
          if lo.op == "gte" && hi.op == "lte" then std.Option.None else std.Option.Some neverNode
        else
          std.Option.None;
    in
    if domA != domB then
      std.Option.Some neverNode
    else if subBound a b then
      std.Option.Some (mkLattice a)
    else if subBound b a then
      std.Option.Some (mkLattice b)
    else if isLower a.op && isUpper b.op then
      checkOpposite a b
    else if isUpper a.op && isLower b.op then
      checkOpposite b a
    else
      std.Option.None;

  # Check whether an integer conjunction has incompatible open bounds like `Int & >3 & <4`.
  intBoundsIncompatible =
    items:
    let
      hasOnlyInt =
        items
        |> std.List.any (
          x:
          let
            n = nodeOf x;
          in
          n.kind == "basic" && n.kinds == [ "int" ]
        );
      bounds =
        items
        |> std.List.filterMap (
          x:
          let
            n = nodeOf x;
          in
          (n.kind == "bound") |> std.Bool.thenSome n
        );
    in
    hasOnlyInt
    && (
      bounds
      |> std.List.any (
        lo:
        lo.op == "gt"
        && builtins.isInt lo.value
        && (
          bounds |> std.List.any (hi: hi.op == "lt" && builtins.isInt hi.value && hi.value - lo.value <= 1)
        )
      )
    );

  # Unify two non-`or`, non-`and` atomic lattice nodes.
  # Returns Option Type: Some t if simplified/unified to a single node (including Never),
  # None if both constraints are compatible and irreducible (stay in `and`).
  unifyPair =
    rawA: rawB:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
    in
    if a.kind == "never" || b.kind == "never" then
      std.Option.Some neverNode
    else if a.kind == "any" then
      std.Option.Some rawB
    else if b.kind == "any" then
      std.Option.Some rawA
    else if sub std.List.empty rawA rawB then
      std.Option.Some rawA
    else if sub std.List.empty rawB rawA then
      std.Option.Some rawB
    else if a.kind == "named" && !a.opaque then
      std.Option.Some (meet a.inner rawB)
    else if b.kind == "named" && !b.opaque then
      std.Option.Some (meet rawA b.inner)
    else if a.kind == "singleton" || b.kind == "singleton" then
      # If either is a concrete scalar/unit and neither subsumed the other, conflict!
      std.Option.Some neverNode
    else if a.kind == "basic" && b.kind == "basic" then
      let
        shared = a.kinds |> std.List.filter (k: b.kinds |> std.List.contains k);
      in
      if std.List.isEmpty shared then
        std.Option.Some neverNode
      else
        std.Option.Some (mkLattice {
          kind = "basic";
          kinds = shared;
        })
    else if a.kind == "basic" && b.kind == "bound" then
      let
        domKinds = domainBasicKinds (boundDomainOf b.op b.value);
        shared = a.kinds |> std.List.filter (k: domKinds |> std.List.contains k);
      in
      if std.List.isEmpty shared then std.Option.Some neverNode else std.Option.None
    else if a.kind == "bound" && b.kind == "basic" then
      let
        domKinds = domainBasicKinds (boundDomainOf a.op a.value);
        shared = b.kinds |> std.List.filter (k: domKinds |> std.List.contains k);
      in
      if std.List.isEmpty shared then std.Option.Some neverNode else std.Option.None
    else if a.kind == "bound" && b.kind == "bound" then
      simplifyBoundPair a b
    else if a.kind == "list" && b.kind == "list" then
      let
        lenA = std.List.length a.elems;
        lenB = std.List.length b.elems;
        maxLen = if lenA > lenB then lenA else lenB;
      in
      if (!isSome a.tail && lenB > lenA) || (!isSome b.tail && lenA > lenB) then
        std.Option.Some neverNode
      else
        let
          elemAt =
            lst: i: if i < std.List.length lst.elems then builtins.elemAt lst.elems i else optValue lst.tail;
          unifiedElems = std.List.generate (i: meet (elemAt a i) (elemAt b i)) maxLen;
          unifiedTail =
            if isSome a.tail && isSome b.tail then
              let
                t = meet (optValue a.tail) (optValue b.tail);
              in
              if isNeverNode t then std.Option.None else std.Option.Some t
            else
              std.Option.None;
        in
        if unifiedElems |> std.List.any isNeverNode then
          std.Option.Some neverNode
        else
          std.Option.Some (mkLattice {
            kind = "list";
            elems = unifiedElems;
            tail = unifiedTail;
          })
    else if a.kind == "struct" && b.kind == "struct" then
      let
        reqKeys = (a.fields |> std.Attrs.keys) ++ (b.fields |> std.Attrs.keys) |> std.List.unique;
        lookupIn =
          s: k:
          if s.fields |> std.Attrs.containsKey k then
            std.Option.Some s.fields.${k}
          else if s.optional |> std.Attrs.containsKey k then
            std.Option.Some s.optional.${k}
          else
            s.rest;
        unifiedFields =
          reqKeys
          |> std.Attrs.fromKeys (
            k:
            let
              inA = lookupIn a k;
              inB = lookupIn b k;
            in
            if isSome inA && isSome inB then meet (optValue inA) (optValue inB) else neverNode
          );
        optKeys =
          (a.optional |> std.Attrs.keys) ++ (b.optional |> std.Attrs.keys)
          |> std.List.unique
          |> std.List.filter (k: !(unifiedFields |> std.Attrs.containsKey k));
        unifiedOptional =
          optKeys
          |> std.List.filterMap (
            k:
            let
              inA = lookupIn a k;
              inB = lookupIn b k;
            in
            if isSome inA && isSome inB then
              let
                v = meet (optValue inA) (optValue inB);
              in
              (!isNeverNode v)
              |> std.Bool.thenSome {
                name = k;
                value = v;
              }
            else
              std.Option.None
          )
          |> std.Attrs.fromEntries;
        unifiedRest =
          if isSome a.rest && isSome b.rest then
            let
              r = meet (optValue a.rest) (optValue b.rest);
            in
            if isNeverNode r then std.Option.None else std.Option.Some r
          else
            std.Option.None;
      in
      if unifiedFields |> std.Attrs.values |> std.List.any isNeverNode then
        std.Option.Some neverNode
      else
        std.Option.Some (mkLattice {
          kind = "struct";
          fields = unifiedFields;
          optional = unifiedOptional;
          rest = unifiedRest;
        })
    else if a.kind == "data" && b.kind == "data" then
      if a.name != b.name then
        std.Option.Some neverNode
      else
        let
          inner = meet a.inner b.inner;
        in
        if isNeverNode inner then
          std.Option.Some neverNode
        else
          std.Option.Some (mkLattice {
            kind = "data";
            inherit (a) name;
            inherit inner;
          })
    else if a.kind == "refine" || b.kind == "refine" then
      let
        superCheck =
          if a.kind == "refine" && b.kind == "refine" then
            meet a.super b.super
          else if a.kind == "refine" then
            meet a.super rawB
          else
            meet rawA b.super;
      in
      if isNeverNode superCheck then std.Option.Some neverNode else std.Option.None
    else
      std.Option.Some neverNode;

  # Insert one atomic conjunct into a simplified conjunction list.
  insertConjunct =
    acc: x:
    let
      step =
        remaining: pending: kept:
        if std.List.isEmpty remaining then
          kept ++ [ pending ]
        else
          let
            h = builtins.head remaining;
            t = std.List.generate (i: builtins.elemAt remaining (i + 1)) (std.List.length remaining - 1);
            merged = unifyPair h pending;
          in
          if isSome merged then
            let
              m = optValue merged;
            in
            if isNeverNode m then [ neverNode ] else step t m kept
          else
            step t pending (kept ++ [ h ]);
    in
    if acc |> std.List.any isNeverNode then [ neverNode ] else step acc x std.List.empty;

  flattenAnd =
    x:
    let
      n = nodeOf x;
    in
    if n.kind == "and" then n.items |> std.List.flatMap flattenAnd else [ x ];

  flattenOr =
    x:
    let
      n = nodeOf x;
    in
    if n.kind == "or" then n.items |> std.List.flatMap flattenOr else [ x ];

  # Join (`⊔`): `a | b`
  join =
    rawB: rawA:
    let
      items = (flattenOr rawA ++ flattenOr rawB) |> std.List.filter (x: !isNeverNode x);
    in
    if std.List.isEmpty items then
      neverNode
    else if items |> std.List.any (x: (nodeOf x).kind == "any") then
      anyNode
    else
      let
        # Drop any branch equal to an earlier branch (keep distinct branches).
        deduped =
          items
          |> std.List.fold std.List.empty (
            acc: x:
            if acc |> std.List.any (y: sub std.List.empty x y && sub std.List.empty y x) then
              acc
            else
              acc ++ [ x ]
          );
      in
      if std.List.length deduped == 1 then
        builtins.head deduped
      else
        mkLattice {
          kind = "or";
          items = deduped;
        };

  # Meet / unification (`⊓`): `a & b`
  meet =
    rawB: rawA:
    let
      a = nodeOf rawA;
      b = nodeOf rawB;
    in
    if a.kind == "never" || b.kind == "never" then
      neverNode
    else if a.kind == "any" then
      rawB
    else if b.kind == "any" then
      rawA
    else if sub std.List.empty rawA rawB then
      rawA
    else if sub std.List.empty rawB rawA then
      rawB
    else if a.kind == "or" then
      a.items |> std.List.map (x: meet rawB x) |> std.List.fold neverNode (acc: x: acc |> join x)
    else if b.kind == "or" then
      b.items |> std.List.map (y: meet y rawA) |> std.List.fold neverNode (acc: x: acc |> join x)
    else
      let
        reduced = (flattenAnd rawA ++ flattenAnd rawB) |> std.List.fold std.List.empty insertConjunct;
      in
      if std.List.isEmpty reduced then
        anyNode
      else if (reduced |> std.List.any isNeverNode) || intBoundsIncompatible reduced then
        neverNode
      else if std.List.length reduced == 1 then
        builtins.head reduced
      else
        mkLattice {
          kind = "and";
          items = reduced;
        };

  # Structured validation with nested paths (like CUE's `Subsume` returning `errors.Error`).
  validateAt =
    path: super: value:
    let
      b = nodeOf super;
      a = nodeOf value;
      fail =
        reason:
        std.Result.Err {
          inherit path reason;
          expected = describeNode b;
          got = describeNode a;
        };
    in
    if sub std.List.empty value super then
      std.Result.Ok value
    else if b.kind == "named" then
      validateAt path b.inner value
    else if b.kind == "and" then
      b.items
      |> std.List.fold (std.Result.Ok value) (
        acc: item: acc |> std.Result.flatMap (_: validateAt path item value)
      )
    else if b.kind == "data" && a.kind == "data" && a.name == b.name then
      validateAt (path ++ [ b.name ]) b.inner a.inner |> std.Result.map (std.Function.const value)
    else if b.kind == "list" && a.kind == "list" then
      let
        lenA = std.List.length a.elems;
        lenB = std.List.length b.elems;
      in
      if lenB > lenA then
        fail "expected at least ${toString lenB} elements, got ${toString lenA}"
      else if !isSome b.tail && lenA > lenB then
        fail "expected exactly ${toString lenB} elements, got ${toString lenA}"
      else
        std.List.generate (
          i:
          let
            expectedElem = if i < lenB then builtins.elemAt b.elems i else optValue b.tail;
          in
          validateAt (path ++ [ "[${toString i}]" ]) expectedElem (builtins.elemAt a.elems i)
        ) lenA
        |> std.List.fold (std.Result.Ok value) (
          acc: res: acc |> std.Result.flatMap (_: res |> std.Result.map (std.Function.const value))
        )
    else if b.kind == "struct" && a.kind == "struct" then
      let
        checkReq =
          b.fields
          |> std.Attrs.keys
          |> std.List.fold (std.Result.Ok value) (
            acc: k:
            acc
            |> std.Result.flatMap (
              _:
              if !(a.fields |> std.Attrs.containsKey k) then
                std.Result.Err {
                  path = path ++ [ k ];
                  expected = describeNode (nodeOf b.fields.${k});
                  got = "<missing>";
                  reason = "missing required field '${k}'";
                }
              else
                validateAt (path ++ [ k ]) b.fields.${k} a.fields.${k} |> std.Result.map (std.Function.const value)
            )
          );
        checkOpt =
          b.optional
          |> std.Attrs.keys
          |> std.List.fold checkReq (
            acc: k:
            acc
            |> std.Result.flatMap (
              _:
              if a.fields |> std.Attrs.containsKey k then
                validateAt (path ++ [ k ]) b.optional.${k} a.fields.${k}
                |> std.Result.map (std.Function.const value)
              else
                std.Result.Ok value
            )
          );
        checkExtra =
          a.fields
          |> std.Attrs.keys
          |> std.List.filter (
            k: !(b.fields |> std.Attrs.containsKey k) && !(b.optional |> std.Attrs.containsKey k)
          )
          |> std.List.fold checkOpt (
            acc: k:
            acc
            |> std.Result.flatMap (
              _:
              if !isSome b.rest then
                std.Result.Err {
                  path = path ++ [ k ];
                  expected = "<disallowed>";
                  got = describeNode (nodeOf a.fields.${k});
                  reason = "unexpected field '${k}' in closed struct";
                }
              else
                validateAt (path ++ [ k ]) (optValue b.rest) a.fields.${k}
                |> std.Result.map (std.Function.const value)
            )
          );
      in
      checkExtra
    else
      fail "value mismatch";

  formatError =
    {
      path,
      expected,
      got,
      reason,
    }:
    let
      prefix = if std.List.isEmpty path then "" else "at .${path |> std.String.join "."}: ";
    in
    "${prefix}${reason} (expected ${expected}, got ${got})";

  unwrapNode =
    node: value:
    if node.kind == "data" then
      value.__value__
    else if node.kind == "named" && !node.opaque then
      unwrapNode (nodeOf node.inner) value
    else
      value;

  mkBound =
    op: value:
    mkLattice {
      kind = "bound";
      inherit op value;
    };

  mapReturn = f: x: if builtins.isFunction x then arg: mapReturn f (x arg) else f x;

  RefineAny = name: pred: std.Any |> std.Value.Refine name pred;
in
{
  std.Value = {
    __functor = _: RefineAny;
    Basic =
      kinds:
      mkLattice {
        kind = "basic";
        kinds = if builtins.isList kinds then kinds else [ kinds ];
      };

    Bound = {
      lt = mkBound "lt";
      lte = mkBound "lte";
      gt = mkBound "gt";
      gte = mkBound "gte";
      ne = mkBound "ne";
      match = mkBound "match";
      notMatch = mkBound "notMatch";
    };

    Refine =
      name: pred: super:
      mkLattice {
        kind = "refine";
        inherit name pred super;
      };

    Named =
      name: inner:
      (
        (inner |> std.Attrs.containsKey "match")
        |> std.Bool.thenAttrs {
          inherit (inner) match matchOr;
        }
      )
      // mkLattice {
        kind = "named";
        opaque = false;
        inherit name inner;
      };

    Opaque =
      name: inner:
      mkLattice {
        kind = "named";
        opaque = true;
        inherit name inner;
      };

    Singleton =
      value:
      mkLattice {
        kind = "singleton";
        inherit value;
      };

    Unit = name: { __tag__ = name; };

    Data =
      name: defaultValue:
      std.Function.callable (value: {
        __tag__ = name;
        __value__ = value;
      })
      // std.Value.from {
        __tag__ = name;
        __value__ = defaultValue;
      };

    Parameterized = default: fn: {
      value- = default fn;
      __functor = self: mapReturn (res: self // res) fn;
    };

    Record =
      {
        fields ? { },
        optional ? { },
        rest ? std.Option.None,
      }:
      mkLattice {
        kind = "struct";
        fields = std.kernel.keysOf fields |> std.Attrs.fromKeys (name: fields.${name});
        optional = std.kernel.keysOf optional |> std.Attrs.fromKeys (name: optional.${name});
        inherit rest;
      };

    Struct = fields: std.Value.Record { inherit fields; };

    OpenStruct =
      fields:
      std.Value.Record {
        inherit fields;
        rest = std.Option.Some std.Any;
      };

    List =
      {
        elems ? std.List.empty,
        tail ? std.Option.None,
      }:
      mkLattice {
        kind = "list";
        inherit elems tail;
      };

    Tuple = elems: std.Value.List { inherit elems; };

    NonEmpty =
      elem:
      std.Value.List {
        elems = [ elem ];
        tail = std.Option.Some elem;
      };

    open =
      value:
      let
        n = nodeOf value;
      in
      if n.kind == "struct" then
        mkLattice (n // { rest = if isSome n.rest then n.rest else std.Option.Some std.Any; })
      else if n.kind == "list" then
        mkLattice (n // { tail = if isSome n.tail then n.tail else std.Option.Some std.Any; })
      else
        value;

    close =
      value:
      let
        n = nodeOf value;
      in
      if n.kind == "struct" then
        mkLattice (n // { rest = std.Option.None; })
      else if n.kind == "list" then
        mkLattice (n // { tail = std.Option.None; })
      else
        value;

    Variant =
      cases:
      let
        names = cases |> std.Attrs.keys;
        node = {
          kind = "or";
          items = cases |> std.Attrs.values;
        };
        dispatch =
          fallback: handlers: value:
          let
            unknown =
              handlers |> std.Attrs.keys |> std.List.filter (name: !(cases |> std.Attrs.containsKey name));
            matched = names |> std.List.filter (name: value |> std.Value.lte cases.${name});
            name = builtins.head matched;
          in
          if !std.List.isEmpty unknown then
            throw "Value.Variant.match: unknown variant handlers [${unknown |> std.String.join ", "}]"
          else if std.List.isEmpty matched then
            throw "Value.Variant.match: expected ${describeNode node}, got ${
              toString (value |> std.Attrs.get "__tag__" |> std.Option.unwrapOr "value")
            }"
          else if std.List.length matched > 1 then
            throw "Value.Variant.match: ambiguous match across [${matched |> std.String.join ", "}]"
          else if handlers |> std.Attrs.containsKey name then
            handlers.${name} (value |> std.Value.unwrap' cases.${name})
          else
            fallback value;
      in
      mkLattice node
      // {
        match =
          handlers: value:
          let
            missing = names |> std.List.filter (name: !(handlers |> std.Attrs.containsKey name));
          in
          if !std.List.isEmpty missing then
            throw "Value.Variant.match: non-exhaustive handlers, missing [${missing |> std.String.join ", "}]"
          else
            dispatch (std.Function.const (throw "unreachable")) handlers value;

        matchOr = dispatch;
      };

    from = value: if isLattice value then value else mkLattice (nodeOf value);

    top = anyNode;
    bottom = neverNode;
    lte = super: value: sub std.List.empty value super;
    gte = value: super: sub std.List.empty value super;
    eq = other: a: (a |> std.Value.lte other) && (other |> std.Value.lte a);
    inherit meet join;
    meetAll = std.List.fold anyNode (acc: x: acc |> meet x);
    joinAll = std.List.fold neverNode (acc: x: acc |> join x);

    abstract = std.Value.Unit "std.Value.abstract";

    interface = schema: std.meta { org.self.interface = schema; };

    interfaceOf =
      iface:
      if std.kernel.isEvaluated iface then
        (std.reflect iface).meta
        |> std.Attrs.get "org"
        |> std.Option.flatMap (std.Attrs.get "self")
        |> std.Option.flatMap (std.Attrs.get "interface")
        |> std.Option.unwrapOr iface
      else
        iface;

    implements =
      iface: obj:
      let
        schema = std.Value.interfaceOf iface;
        target =
          if std.kernel.isEvaluated obj then
            std.kernel.keysOf obj |> std.Attrs.fromKeys (k: obj.${k})
          else
            obj;
        node = nodeOf schema;
        fieldsOk =
          if node.kind == "struct" then
            node.fields
            |> std.Attrs.entries
            |> std.List.all (
              { name, value }:
              (target |> std.Attrs.containsKey name)
              && target.${name} != std.Value.abstract
              && (if (nodeOf value).kind == "callable" then isCallable target.${name} else true)
            )
          else
            true;
      in
      fieldsOk && (target |> std.Value.lte schema);
    isNever = isNeverNode;
    disjoint = other: a: (a |> meet other) |> isNeverNode;
    inherit isConcrete isLattice;

    validate = super: value: validateAt std.List.empty super value;
    inherit formatError;

    check = schema: value: (value |> std.Value.lte schema) |> std.Bool.thenSome value;
    check' =
      schema: value:
      value
      |> std.Value.validate schema
      |> std.Result.match {
        Ok = std.Function.id;
        Err = err: throw (formatError err);
      };

    unwrap =
      schema: value:
      (value |> std.Value.lte schema) |> std.Bool.thenSome (value |> std.Value.unwrap' schema);
    unwrap' =
      schema: value:
      unwrapNode (nodeOf schema) value
      |> std.kernel.throwIf (!(value |> std.Value.lte schema)) "expected ${std.Value.describe schema}";

    describe = value: describeNode (nodeOf value);
  };

  std.boundary.implicit.tag = std.Attrs.containsKey "__tag__";

  std.Any =
    std.doc ''
      Top of the value lattice (`⊤`); subsumes every value.
    ''
    <| anyNode;

  std.Never =
    std.doc ''
      Bottom of the value lattice (`⊥`); subsumes no values.
    ''
    <| neverNode;

  std.Null =
    std.doc ''
      Null value schema (`null`).
    ''
    <| std.Value.Basic "null";

  std.Unit =
    std.doc ''
      Single-inhabitant unit value (used by `Functor.void` and `Alternative.guard` instead of `null`).
    ''
    <| std.Value.Unit "std.Unit";

  std.Number =
    std.doc ''
      Numeric union (`std.Int | std.Float`).
    ''
    <| std.Value.Basic [
      "int"
      "float"
    ];

  std.Callable =
    std.doc ''
      Any callable Nix value (a lambda or an attrset with `__functor`, including constructors like `Option.Some`).
    ''
    <| mkLattice { kind = "callable"; };
}
