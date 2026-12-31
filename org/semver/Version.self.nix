{ std }:
std.document ''
  Semantic version (`{ major; minor; patch; }`), implementing composed `Orderable` and `Steppable`.
''
<| std.define (
  self:
  std.test.suite {
    steppable- = (std.metadata.of' std.Steppable).std.test.spec;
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
      (std.Integer.by (version: version.major))
      (std.Integer.by (version: version.minor))
      (std.Integer.by (version: version.patch))
    ];

    steppable- = std.Steppable;

    next = version: std.Option.Some (version // { patch = version.patch + 1; });
    prev =
      version:
      version.patch
      |> std.Integer.gt 0
      |> std.Bool.thenSome (version // { patch = version.patch |> std.Integer.sub 1; });

    format =
      version:
      "${std.Integer.toString version.major}.${std.Integer.toString version.minor}.${std.Integer.toString version.patch}";
  }
)
