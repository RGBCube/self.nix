# Core Self 3.0 language primitives and inherent `self`-delimiter file discovery.
prelude:
prelude.fix (
  boot:
  let
    rawMetadata = metadata: value: boot.kernel.expression "metadata" { inherit metadata value; };
    rawDocument =
      text:
      rawMetadata {
        org.markdown.documentation = text |> prelude.String.stripEnd "\n" |> prelude.Option.unwrapOr text;
      };

    implicitAtoms = {
      evaluated = boot.raw.isObject;
      tag = prelude.Attrs.containsKey "__tag__";
      derivation = attrs: builtins.isAttrs attrs && (attrs ? type) && attrs.type == "derivation";
    };

    # Parse `<path>.self.<label>.nix` (splitting stem on `.` at the first `"self"` segment):
    #   - segments before `"self"` -> nested slot path relative to current directory
    #   - segments after `"self"`  -> organizational label (ignored for path; merged via `std.merge`)
    #   - no `"self"` segment (or dotfile) -> ignored (plain `.nix` file)
    parseSelfFile =
      name:
      if prelude.String.startsWith "." name then
        prelude.Option.None
      else
        prelude.String.stripEnd ".nix" name
        |> prelude.Option.flatMap (
          stem:
          let
            parts = prelude.String.splitDot stem;
          in
          parts
          |> prelude.List.findIndex (part: part == "self")
          |> prelude.Option.map (index: prelude.List.take index parts)
        );

    nestPath =
      path: value:
      if prelude.List.isEmpty path then
        value
      else
        { ${prelude.List.head' path} = nestPath (prelude.List.tail' path) value; };

    loadFile =
      filePath:
      let
        loaded = import filePath;
      in
      if builtins.isFunction loaded then boot.raw.object loaded else loaded;
  in
  {
    kernel = import ./kernel.nix prelude boot.raw;

    discoverDirectory =
      dir:
      let
        entries = builtins.readDir dir |> prelude.Attrs.entries;
        definitions =
          entries
          |> prelude.List.filterMap (
            { name, value }:
            if prelude.String.startsWith "." name then
              prelude.Option.None
            else if value == "directory" then
              boot.discoverDirectory (dir + "/${name}")
              |> prelude.Option.map (subtree: {
                ${name} = subtree;
              })
            else if value == "regular" then
              parseSelfFile name
              |> prelude.Option.map (relativePath: nestPath relativePath (loadFile (dir + "/${name}")))
            else
              prelude.Option.None
          );
      in
      if prelude.List.isEmpty definitions then
        prelude.Option.None
      else
        prelude.Option.Some (boot.raw.merge.concat definitions);

    # Unwrapped core functions used internally by `boot/kernel.nix` and `boot/default.nix`.
    raw = {
      object =
        fn:
        if (fn ? __self__) && fn.__self__ == "object" then
          fn
        else
          boot.kernel.expression "object" { inherit fn; };

      resend = fn: boot.kernel.expression "resend" { inherit fn; };

      merge = {
        __functor = self: self.combine;
        empty = boot.kernel.expression "empty" { };
        combine = snd: fst: boot.kernel.expression "merge" { inherit fst snd; };
        concat = prelude.List.fold boot.raw.merge.empty (acc: item: acc |> boot.raw.merge.combine item);
      };

      atom = {
        __functor = _: value: boot.kernel.expression "atom" { inherit value; };
        implicit = boot.raw.atom implicitAtoms;
      };

      isObject = prelude.Attrs.containsKey "__mirror__";

      mirrorOf =
        value:
        let
          mirror =
            value.__mirror__ |> boot.kernel.throwIf (!boot.raw.isObject value) "std.mirrorOf: expected an object";
        in
        {
          inherit (mirror) metadata slots;
        };

      metadataOf = value: (boot.raw.mirrorOf value).metadata;

      keysOf =
        value:
        if boot.raw.isObject value then
          (boot.raw.mirrorOf value).slots.all
        else
          value |> prelude.Attrs.keys;

      evaluate =
        definition:
        boot.kernel.runtime.evaluateObject {
          definitions = definition |> boot.kernel.definition.flatten { };
        };

      fork =
        delta: target:
        let
          mirror =
            target.__mirror__ |> boot.kernel.throwIf (!boot.raw.isObject target) "std.fork: expected an object";
        in
        boot.kernel.runtime.evaluateObject {
          inherit (mirror) parent path root;
          origin =
            if prelude.List.isEmpty mirror.path then prelude.Option.Some mirror.path else prelude.Option.None;
          definitions =
            (mirror.definitions |> prelude.List.map (entry: entry // { forkDepth = entry.forkDepth + 1; }))
            ++ (delta |> boot.kernel.definition.flatten { });
        };

      when = cond: content: if cond then content else boot.raw.merge.empty;
    };

    # Documented Self definitions installed into the base `std` object.
    primitives = {
      inherit (boot) kernel;
      inherit (boot.raw) atom;
      merge = boot.raw.merge // {
        empty = boot.raw.atom boot.raw.merge.empty;
      };

      object = rawDocument "Marks a lambda (`{ self, ... }: ...`) as a Self object definition." boot.raw.object;
      resend = rawDocument "Wraps an undirected resend function (`prev: ...`) that transforms an earlier slot definition." boot.raw.resend;
      metadata = rawDocument "Attaches a Self metadata definition (evaluated into the object/slot mirror's `.metadata` Self tree) to any value or Self object." rawMetadata;
      document = rawDocument "Attaches markdown documentation (`org.markdown.documentation` in mirror metadata) to any value or Self object." rawDocument;
      isObject = rawDocument "Returns whether `value` is an evaluated Self object (carries `__mirror__`)." boot.raw.isObject;
      mirrorOf = rawDocument "Returns the local Self mirror (`{ metadata; slots; }`) of an object." boot.raw.mirrorOf;
      metadataOf = rawDocument "Returns the metadata Self object (`(std.mirrorOf object).metadata`) of an object." boot.raw.metadataOf;
      keysOf = rawDocument "Returns the regular slot names of a Self object, or the attribute keys of a plain Nix attrset." boot.raw.keysOf;
      evaluate = rawDocument "Evaluates a standalone local Self root object from `definition` (zero implicit globals)." boot.raw.evaluate;
      fork =
        rawDocument ''
          Copy-on-Write forks a Self object (or root object) with `delta` layered at higher precedence.
          Forking a root re-roots scope inside the fork so transitive lookups see the overlaid definitions.
        ''
        <| boot.raw.fork;
      when = rawDocument "Conditional definition (`std.merge.empty` when false, the monoid identity)." boot.raw.when;
    };
  }
)
