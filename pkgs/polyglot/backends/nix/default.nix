{ lib, schema, plan, scope ? schema.root, service ? false }:
let
  presentations.bird.root = import ./presentations/bird;
  resolvers.bird.root = if schema.scopes ? bgp then import ./presentations/bird/resolve.nix else null;
in
import ./runtime.nix {
  inherit lib schema plan scope service;
  resolver = resolvers.${schema.host.name}.${scope} or null;
  presentation = presentations.${schema.host.name}.${scope} or null;
}
