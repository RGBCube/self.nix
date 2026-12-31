{ std, org }:
let
  releases = [
    {
      major = 1;
      minor = 10;
      patch = 0;
    }
    {
      major = 1;
      minor = 2;
      patch = 3;
    }
    {
      major = 1;
      minor = 2;
      patch = 1;
    }
    {
      major = 0;
      minor = 9;
      patch = 0;
    }
  ];
in
std.define (
  self:
  std.test {
    sorted =
      self.sorted
      |> std.List.map org.semver.Version.display
      |> std.test.eq [
        "0.9.0"
        "1.2.1"
        "1.2.3"
        "1.10.0"
      ];
    latest =
      self.latest |> std.Option.map org.semver.Version.display |> std.test.eq (std.Option.Some "1.10.0");
    patches =
      self.patches
      |> std.List.map org.semver.Version.display
      |> std.test.eq [
        "1.2.1"
        "1.2.2"
        "1.2.3"
      ];
  }
  <| {
    sorted = releases |> org.semver.Version.sort |> std.atom;

    latest = releases |> std.List.maxBy (left: right: left |> org.semver.Version.lt right);

    patches =
      {
        major = 1;
        minor = 2;
        patch = 1;
      }
      |> org.semver.Version.rangeInclusive {
        major = 1;
        minor = 2;
        patch = 3;
      }
      |> std.atom;
  }
)
