{ lib }:

peers:

let
  enabled = builtins.filter (peer: !peer.disabled) (builtins.attrValues peers);
  addresses = side: lib.unique (builtins.filter (address: address != null) (map (peer: peer.${side}.address) enabled));
in
{
  neighbors = addresses "neighbor";
  sources = addresses "local";
}
