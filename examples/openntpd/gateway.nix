# Time for a site from two servers and a pool. A server whose time is far from the HTTPS
# constraint is ignored.
{ lib, ... }:
let
  networks = [ "10.0.0.1" "2001:db8:10::1" ];
  servers = {
    "ntp-a.example.test" = [{ weight = 5; }];
    "ntp-b.example.test" = [ ];
  };
in
{
  services.openntpd.settings.directives = lib.mkMerge [
    (map (address: { listen = { inherit address; }; }) networks)
    [
      { servers = { address = "pool.example.test"; options = [{ weight = 1; }]; }; }
      { constraint = { url = "https://www.example.test/"; addresses = [ "192.0.2.80" "2001:db8::80" ]; }; }
    ]
    (lib.mapAttrsToList (address: options: { server = { inherit address options; }; }) servers)
  ];
}
