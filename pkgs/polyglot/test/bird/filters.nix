{ lib, schema }:
let
  string = s: { constant = [{ TEXT = [ "\"${s}\"" ]; }]; };
  known = name: { CF_SYM_KNOWN = [ name ]; };
  # both references have explicit wrapper rules on the earlier grammar
  separate = schema.grammar.rules ? symbol_value;
  value = name: if separate then { symbol_value = [{ symbol_known = [ (known name) ]; }]; } else { lvalue = [ (known name) ]; };
  exit = action: { "break_command var_list_r ';'" = [{ ${action} = [ ]; } { "" = [ ]; }]; };
  command = body: { command = body; };
  customer = value "CUSTOMER_CLASS";
  predicate = {
    args = [{ name = "class_name"; type.STRING = [ ]; }];
    return.BOOL = [ ];
    vars = [{ name = "selected"; type.BOOL = [ ]; }];
    exec = [
      (command { ${if separate then "symbol_known '=' term ';'" else "lvalue '=' term ';'"} = [ (known "selected") { "term '=' term" = [ (value "class_name") customer ]; } ]; })
      (command { "RETURN term ';'" = [ (value "selected") ]; })
    ];
  };
  call = name: arg:
    let params = { var_list_r = [{ term = [ arg ]; }]; }; in
    if separate then { "symbol_known '(' var_list ')'" = [ (known name) params ]; }
    else { "CF_SYM_KNOWN '(' var_list ')'" = [ name params ]; };
  acceptIf = cond: command { "IF term THEN cmd" = [{ function_call = [ cond ]; } (exit "ACCEPT")]; };
  # explicit symbol leaves remain references when a local shadows a keyword
  shadow.settings.syntax = {
    function.is_allowed = {
      args = [{ name = "true"; type.BOOL = [ ]; }];
      return.BOOL = [ ];
      exec = [ (command { "RETURN term ';'" = [ (value "true") ]; }) ];
    };
    filter.check_local.exec = [
      { var = { name = "true"; type.BOOL = [ ]; value.constant = [{ FALSE = [ ]; }]; }; }
      (acceptIf (call "is_allowed" (value "true")))
      (command (exit "REJECT"))
    ];
  };
  functions.settings.syntax = { define.CUSTOMER_CLASS = string "customer"; function.is_customer = predicate; };
  policies = { prefer_customer = "customer"; reject_transit = "transit"; };
  decisions.settings.syntax.filter = lib.mapAttrs
    (_: class: {
      exec = [ (acceptIf (call "is_customer" (string class))) ];
    })
    policies;
  fallback.settings.syntax.filter = lib.mapAttrs
    (_: _: {
      exec = lib.mkAfter [ (command (exit "REJECT")) ];
    })
    policies;
  routes.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
    template.bgp.base_peer.local.as = 64512;
    template.bgp.base_peer.ipv4 = { import.filter = "prefer_customer"; export = "none"; };
    protocol.bgp.transit4 = { from = "base_peer"; neighbor = { address = "192.0.2.11"; as = 64513; }; };
  };
in
[ routes fallback decisions functions shadow ]
