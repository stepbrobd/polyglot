{ lib, schema, plan, scope ? schema.root, service ? false }:
let
  presentations.bird.root = {
    order = import ./presentations/bird;
    calls = import ./presentations/bird/calls.nix;
  };
  resolvers.bird.bgp = import ./presentations/bird/resolve.nix;
in
import ./runtime.nix {
  inherit lib schema plan scope service;
  resolvers = resolvers.${schema.host.name} or { };
  presentation = presentations.${schema.host.name}.${scope} or { };
}
