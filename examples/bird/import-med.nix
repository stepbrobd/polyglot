{ config, ... }:
let
  inherit (config.services.bird.settings) filter;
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
      vars = [{ name = "total_med"; type = "int"; }];
      exec = [
        "total_med = base_med + link_cost;"
        "total_med = total_med + bgp_med;"
        "return total_med / 2;"
      ];
    };

    # adjusted_med is declared first because the text names it
    filter.set_med.exec = [
      "bgp_med = adjusted_med(10, 4);"
      "accept;"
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
