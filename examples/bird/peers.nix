{ lib }:

resolved:

let
  require = field: fact:
    if fact.state == "known" then fact.value
    else throw "BIRD peer query needs ${field} (${fact.reason or fact.state})";
  names = require "closed membership" resolved.membership;
  peer = name:
    let fields = resolved.protocol.bgp.${name}.parsed; in
    lib.optional (!(require "${name}.disabled" fields.disabled)) {
      inherit name;
      remote = require "${name}.neighbor.address" fields.neighbor.address;
      source =
        if fields.local.address.state == "absent" then null
        else require "${name}.local.address" fields.local.address;
    };
  enabled = lib.concatMap peer names;
in
{
  neighbors = lib.unique (map (p: p.remote) enabled);
  sources = lib.unique (builtins.filter (s: s != null) (map (p: p.source) enabled));
}
