{ lib, schema, evaluate }:
let
  empty = { "" = [ ]; };
  condition = { constant = [{ TRUE = [ ]; }]; };
  reject = {
    "break_command var_list_r ';'" = [{ REJECT = [ ]; } empty];
  };
  inline.function_body = [{
    "function_vars '{' cmds '}'" = [
      empty
      { cmds_int = [{ cmd_prep = [{ cmd_var = [{ cmd = [ reject ]; }]; }]; }]; }
    ];
  }];
  prefix4.net_ = [{ net_ip_ = [{ net_ip4_ = [{ "IP4 pxlen4" = [ "192.0.2.0" { "'/' NUM" = [ "24" ]; } ]; }]; }]; }];
  prefix6.net_ip6_ = [{ "net_ip6_slash NUM" = [{ "IP6 '/'" = [ "2001:db8::" ]; } "32"]; }];
  flow6.net_ = [{
    net_flow_ = [{
      net_flow6_ = [{
        "FLOW6 '{' flow_builder_init flow_builder_set_ipv6 flow6_opts '}'" = [
          empty
          empty
          { "flow6_opts flow6_item ';'" = [ empty { "flow_srcdst net_ip6" = [{ DST = [ ]; } prefix6]; } ]; }
        ];
      }];
    }];
  }];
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
            variant = arg.alternatives ++ [{ filter = "allow_routes"; } { where = condition; } { inherit inline; }];
            integer_expr = lib.unique (builtins.head arg.ranges);
            ip = [ "192.0.2.5" "2001:db8::5" ];
            symbol = if f.name == "igp-table" then [ [ "master4" "master6" ] ] else [ "master6" ];
            syntax = {
              net_any = [{
                network = if family == "ipv4" then prefix4 else flow6;
                policy.where = condition;
              }];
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
      filter.allow_routes.exec = [ "accept" ];
      table.${family}.tested_routes = { };
      template.${protocol} = builtins.listToAttrs (lib.imap0 entry (lib.concatMap values fields));
    };
in
{
  fields-channel = sample "channel" "static" "ipv4";
  fields-bgp = sample "bgp.channel" "bgp" "ipv4";
  fields-flow = sample "bgp.flow" "bgp" "flow6";
}
