{ self, std, ... }:
std.document ''
  Semantic version (`{ major; minor; patch; }`), implementing composed `Orderable` and `Steppable`.
''
<| std.test.suite {
  steppable- = (std.metadataOf std.Steppable).std.test.spec;
  target = self;
  values = [
    {
      major = 0;
      minor = 9;
      patch = 0;
    }
    {
      major = 1;
      minor = 2;
      patch = 1;
    }
    {
      major = 1;
      minor = 2;
      patch = 3;
    }
    {
      major = 1;
      minor = 10;
      patch = 0;
    }
  ];

  cases = {
    format =
      self.format {
        major = 1;
        minor = 2;
        patch = 3;
      }
      |> std.test.eq "1.2.3";
  };
}
<| {
  orderable- = std.Orderable.chain [
    (std.Integer.by (v: v.major))
    (std.Integer.by (v: v.minor))
    (std.Integer.by (v: v.patch))
  ];

  steppable- = std.Steppable;

  next = v: std.Option.Some (v // { patch = v.patch + 1; });
  prev = v: (v.patch > 0) |> std.Boolean.thenSome (v // { patch = v.patch - 1; });

  format = v: "${toString v.major}.${toString v.minor}.${toString v.patch}";
}
