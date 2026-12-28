{ lib, schema, evaluate }:
let
  # each template exercises a single field without conflicts between settings
  sample = id: protocol: family:
    let
      fields = builtins.filter (f: !(builtins.elem f.name [ "statements" "table" ])) schema.scopes.${id};
      values = f:
        let
          arg = builtins.head f.args;
          samples = {
            boolean = [ true false ] ++ (arg.alternatives or [ ]);
            enum = arg.tokens;
            named_choice = arg.tokens;
            integer_expr = lib.unique (builtins.head arg.ranges);
            ip = [ "192.0.2.5" "2001:db8::5" ];
            symbol = if f.name == "igp-table" then [ [ "master4" "master6" ] ] else [ "master6" ];
            syntax = {
              debug_mask = [{ ALL = [ ]; } { OFF = [ ]; }];
              limit_spec = [{ OFF = [ ]; } { "expr limit_action" = [{ NUM = [ "100000" ]; } { "ACTION WARN" = [ ]; }]; }];
              settle = [{ "expr_us expr_us" = map (n: { "expr MS" = [{ NUM = [ n ]; }]; }) [ "10" "100" ]; }];
            }.${arg.start};
          };
        in
        map (value: { table = "tested_routes"; ${f.name} = value; }) samples.${arg.kind};
      entry = i: channel: lib.nameValuePair "sample_${toString i}" { ${family} = channel; };
    in
    evaluate {
      protocol.device.links = { };
      table.${family}.tested_routes = { };
      template.${protocol} = builtins.listToAttrs (lib.imap0 entry (lib.concatMap values fields));
    };
in
{
  fields-channel = sample "channel" "static" "ipv4";
  fields-bgp = sample "bgp.channel" "bgp" "ipv4";
  fields-flow = sample "bgp.flow" "bgp" "flow6";
}
