{ lib, schema, plan, evaluate, network, template }:
let
  # one tree for each operand without a keyword alternative
  empty = { "" = [ ]; };
  number = { term = [{ constant = [{ NUM = [ "10" ]; }]; }]; };
  target.ec_item = [{ "'(' ec_kind ',' cnum ',' cnum ')'" = [{ RT = [ ]; } number number]; }];
  trees = {
    evpn_targets = target;
    filter."$@ filter_body" = [{ function_body = [{ "function_vars '{' cmds '}'" = [ empty empty ]; }]; }];
    net_ip6.net_ip6_ = [
      (if schema.grammar.rules ? net_ip6_slash
      then { "net_ip6_slash NUM" = [{ "IP6 '/'" = [ "2001:db8::" ]; } "32"]; }
      else { "IP6 '/' NUM" = [ "2001:db8::" "32" ]; })
    ];
    symbol.CF_SYM_KNOWN = [ "worker" ];
  };
  # the implicit group express would hide the keyword
  groups = {
    declarations = [{
      thread_group = [{
        "thread_group_start thread_group_opt_list thread_group_end" = [
          { "THREAD GROUP symbol" = [{ CF_SYM_UNDEFINED = [ "worker" ]; }]; }
          {
            "'{' thread_group_opts '}'" = [{
              "thread_group_opts thread_group_opt ';'" = [ empty { "DEFAULT bool" = [ empty ]; } ];
            }];
          }
          empty
        ];
      }];
    }];
  };
  # use one template per field so mutually exclusive alternatives are exercised
  headers = builtins.filter (h: lib.hasPrefix "template-" h.name && h.name != "template-bgp") schema.scopes.root;
  samples = header:
    let
      body = (lib.findFirst (a: a.name == "body") null header.args).scope;
      fields = builtins.filter (f: f.name != "statements") schema.scopes.${body};
      id = lib.removePrefix "template-" header.name;
      defaults = builtins.head (builtins.attrValues template.${id});
      sample = i: f:
        let
          key = f.name;
          channel = lib.any (arg: arg.kind == "block") f.args;
          family = lib.removeSuffix "-multicast" key;
          target = "routes_${toString i}";
          base =
            if lib.hasPrefix "ospf" id then { area = [ 0 ]; }
            else if !channel then builtins.removeAttrs defaults (lib.optional (key == "ecmp") "ecmp-limit")
            else if id == "l3vpn" && builtins.elem key [ "ipv6" "vpn6" ] then {
              ipv6 = { };
              vpn6.table = "vpn_routes6"; inherit (defaults) statements;
            }
            else if builtins.elem id [ "bridge" "evpn" "l3vpn" ] then defaults
            else { };
          argument = arg: {
            block.table = target;
            boolean = id != "pipe" || key != "import-keep-filtered";
            integer =
              if !(arg ? symbol) then [ 0 ]
              else if builtins.elem key [ "tx-buffer-limit" "ecmp-limit" "vni" ] then builtins.elemAt (builtins.head arg.ranges) 1
              else if lib.hasSuffix "version" key then 1 else 10;
            symbol = if key == "peer-table" then "backup" else if key == "igp-table-ipv6" then "master6" else "master4";
            ip = "192.0.2.1";
            quoted = if arg.length.max <= 255 then lib.concatStrings (lib.replicate arg.length.max "x") else "testcase";
            syntax = if arg ? alternatives then builtins.head arg.alternatives else trees.${arg.start};
            variant.ms = 10;
          }.${arg.kind};
          value =
            if f.args == [ ] then true
            else if builtins.length f.args == 1 then argument (builtins.head f.args)
            else builtins.listToAttrs (map (arg: lib.nameValuePair arg.name (argument arg)) f.args);
        in
        {
          template.${id}."sample_${toString i}" = base // lib.setAttrByPath (plan.${body}.fields.${key}.path or [ key ]) value;
        } // lib.optionalAttrs channel { table.${family}.${target} = { }; };
      grouped = lib.partition (f: f.name == "express-thread-group") fields;
      batches =
        # device permits a single declaration per file
        if id == "device" then map lib.singleton (lib.imap0 sample fields)
        else [ (lib.imap0 sample grouped.wrong) ]
          ++ lib.optional (grouped.right != [ ]) ([ groups ] ++ lib.imap0 sample grouped.right);
      render = i: batch: lib.nameValuePair "fields-${id}-${toString i}"
        (evaluate (lib.foldl' lib.recursiveUpdate network batch));
    in
    lib.imap0 render batches;
in
builtins.listToAttrs (lib.concatMap samples headers)
