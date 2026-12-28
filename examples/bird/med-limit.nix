{ syntax }:
{ config, ... }:
let
  inherit (config.services.bird.settings.syntax) function filter;
  inherit (syntax.build) cmd term constant type break_command var_list_r;
  number = n: term.constant (constant.num (toString n));
  reference = name:
    if syntax.build ? symbol_value then
      term.symbol-value (syntax.build.symbol_value.symbol-known (syntax.build.symbol_known.cf-sym-known name))
    else term.lvalue (syntax.build.lvalue.cf-sym-known name);
  med =
    if syntax.build ? dynamic_attr then term.dynamic-attr syntax.build.dynamic_attr.bgp-med
    else reference "bgp_med";
  # concrete syntax requires parentheses around the sum
  total = term."()" (term."+" (reference "advertised") (reference "baseline"));
  average = term."/" total (number 2);
  exit = action: cmd.break-command action var_list_r.empty;
in
{
  services.bird.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
    syntax.function.within_limit = {
      args = [
        { name = "advertised"; type = type.int; }
        { name = "baseline"; type = type.int; }
      ];
      return = type.bool;
      exec = [{ command = cmd.return (term."<=" average (number 5)); }];
    };
    syntax.filter.admit_metric.exec = [
      { command = cmd.if-then (term."!" (term.defined med)) (exit break_command.reject); }
      { command = cmd.if-then (function.within_limit med (number 4)) (exit break_command.accept); }
      { command = exit break_command.reject; }
    ];
    protocol.bgp.transit4 = {
      local.as = 64512;
      neighbor = { address = "192.0.2.11"; as = 64513; };
      ipv4 = { import = filter.admit_metric { }; export = "none"; };
    };
  };
}
