{ config, ... }:
let
  inherit (config.services.bird.settings) function filter;
in
{
  services.bird.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };

    function.adjusted_med = {
      return = "int";
      args = [
        { name = "base_med"; type = "int"; }
        { name = "link_cost"; type = "int"; }
      ];
      vars.total_med = "int";
      exec = [
        { assign = [ "total_med" { plus = [ "base_med" "link_cost" ]; } ]; }
        { assign = [ "total_med" { plus = [ "total_med" { attribute = "bgp_med"; } ]; } ]; }
        { return.divide = [ "total_med" 2 ]; }
      ];
    };

    filter.set_med.exec = [
      { assign = [{ attribute = "bgp_med"; } (function.adjusted_med 10 4)]; }
      "accept"
    ];

    protocol.bgp.transit4 = {
      local.as = 64512;
      neighbor = { address = "192.0.2.11"; as = 64513; };
      ipv4 = {
        import = filter.set_med { };
        export = "none";
      };
    };
  };
}
