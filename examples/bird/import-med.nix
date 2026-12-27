{
  services.bird.settings = [
    { router-id = "192.0.2.10"; }
    { protocol-device.name = "links"; }
    {
      function = {
        name = "adjusted_med";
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
    }
    {
      filter = {
        name = "set_med";
        exec = [
          { assign = [{ attribute = "bgp_med"; } { call = { name = "adjusted_med"; args = [ 10 4 ]; }; }]; }
          "accept"
        ];
      };
    }
    {
      protocol-bgp = {
        name = "transit4";
        body = {
          local-as = 64512;
          neighbor = { address = "192.0.2.11"; as = 64513; };
          ipv4 = {
            import.filter = "set_med";
            export = "none";
          };
        };
      };
    }
  ];
}
