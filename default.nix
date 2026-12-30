# Boots the entire repository as a single local Self lobby via inherent file discovery.
#
# Examples:
#   nix eval --json -f . --apply "lobby: lobby |> lobby.std.test.run'"
#   nix eval -f . example.alice.greeting
import ./boot ./.
