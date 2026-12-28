{ syntax }:
{ config, ... }:
let
  inherit (config.services.bird.settings) function filter;
  inherit (syntax.build) cmd cmd_var term constant type break_command var_list_r;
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
  when = condition: action: cmd_var.cmd (cmd.if-then condition (exit action));
in
{
  services.bird.settings = {
    router-id = "192.0.2.10";
    protocol.device.links = { };
    function.within_limit = {
      args = [
        { name = "advertised"; type = type.int; }
        { name = "baseline"; type = type.int; }
      ];
      return = type.bool;
      exec = [ (cmd_var.cmd (cmd.return (term."<=" average (number 5)))) ];
    };
    filter.admit_metric.exec = [
      (when (term."!" (term.defined med)) break_command.reject)
      (when (function.within_limit med (number 4)) break_command.accept)
      (cmd_var.cmd (exit break_command.reject))
    ];
    protocol.bgp.transit4 = {
      local.as = 64512;
      neighbor = { address = "192.0.2.11"; as = 64513; };
      ipv4 = { import = filter.admit_metric { }; export = "none"; };
    };
  };
}
