{ std }:
std.document ''
  Semantic version (`{ major; minor; patch; }`), implementing composed `Orderable`, `Steppable`, `Displayable`, and `Describable`.
''
<| std.define (
  self:
  std.test.suite {
    steppable- = std.test.spec.of' std.Steppable;
    displayable- = std.test.spec.of' std.Displayable;
    describable- = std.test.spec.of' std.Describable;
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
      display =
        self.display {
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
    displayable- = std.Displayable;
    describable- = std.Describable;

    next = version: std.Option.Some (version // { patch = version.patch + 1; });
    prev =
      version:
      version.patch
      |> std.Integer.gt 0
      |> std.Bool.thenSome (version // { patch = version.patch |> std.Integer.sub 1; });

    display =
      version:
      "${std.Integer.display version.major}.${std.Integer.display version.minor}.${std.Integer.display version.patch}";
    describe = self.display;
  }
)
