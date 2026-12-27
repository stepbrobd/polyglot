{ lib, ... }:
{
  services.bird.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
    template.bgp.upstream = {
      local.as = 64512;
      hold-time = lib.mkDefault 90;
    };
    protocol.bgp.transit6 = {
      from = "upstream";
      neighbor.address = "2001:db8::1";
      ipv4.import = "none";
      ipv6.import = "none";
    };
  };
}
