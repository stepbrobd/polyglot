{ lib, ... }:
{
  services.bird.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
    protocol.bgp.transit4 = {
      local.as = 64512;
      hold-time = lib.mkDefault 90;
      neighbor.address = "192.0.2.11";
      ipv4.import = "none";
    };
  };
}
