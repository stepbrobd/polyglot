{ lib, syntax }:
let
  inherit (syntax.build) cmd cmd_var term constant type break_command var_list_r;
  string = s: term.constant (constant.text ''"${s}"'');
  separate = syntax.build ? symbol_value;
  target = if separate then syntax.build.symbol_known.cf-sym-known else syntax.build.lvalue.cf-sym-known;
  value = name:
    if separate then term.symbol-value (syntax.build.symbol_value.symbol-known (target name))
    else term.lvalue (target name);
  assign = if separate then cmd."=(symbol-known,term)" else cmd."=";
  exit = action: cmd.break-command action var_list_r.empty;
  command = cmd_var.cmd;
  predicate = {
    args = [{ name = "class_name"; type = type.string; }];
    return = type.bool;
    vars = [{ name = "selected"; type = type.bool; }];
    exec = [
      (command (assign (target "selected") (term."=" (value "class_name") (value "CUSTOMER_CLASS"))))
      (command (cmd.return (value "selected")))
    ];
  };
  acceptIf = cond: command (cmd.if-then cond (exit break_command.accept));
  # explicit symbol leaves remain references when a local shadows a keyword
  hidden."type symbol '=' term ';'" = [ type.bool { CF_SYM_UNDEFINED = [ "true" ]; } (term.constant constant.false) ];
  shadow = { config, ... }: {
    settings = {
      function.is_allowed = {
        args = [{ name = "true"; type = type.bool; }];
        return = type.bool;
        exec = [ (command (cmd.return (value "true"))) ];
      };
      filter.check_local.exec = [
        (cmd_var.var hidden)
        (acceptIf (config.settings.function.is_allowed (value "true")))
        (command (exit break_command.reject))
      ];
    };
  };
  functions.settings = { syntax.define.CUSTOMER_CLASS = string "customer"; function.is_customer = predicate; };
  policies = { prefer_customer = "customer"; reject_transit = "transit"; };
  decisions = { config, ... }: {
    settings.filter = lib.mapAttrs
      (_: class: {
        exec = [ (acceptIf (config.settings.function.is_customer (string class))) ];
      })
      policies;
  };
  fallback.settings.filter = lib.mapAttrs
    (_: _: {
      exec = lib.mkAfter [ (command (exit break_command.reject)) ];
    })
    policies;
  routes = { config, ... }: {
    settings = {
      router-id = "192.0.2.10";
      protocol.device.links = { };
      template.bgp.base_peer.local.as = 64512;
      template.bgp.base_peer.ipv4 = { import = config.settings.filter.prefer_customer { }; export = "none"; };
      protocol.bgp.transit4 = { from = "base_peer"; neighbor = { address = "192.0.2.11"; as = 64513; }; };
    };
  };
in
[ routes fallback decisions functions shadow ]
