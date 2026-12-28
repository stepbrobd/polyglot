{ base, schema, root, inspect, rejects }:
let
  ret = value: { command."RETURN term ';'" = [ value ]; };
  exit = action: { "break_command var_list_r ';'" = [{ ${action} = [ ]; } { "" = [ ]; }]; };
  number = { constant = [{ NUM = [ "7" ]; }]; };
  defined = { "DEFINED '(' term ')'" = [ number ]; };
  fn = input: {
    args = [{ name = "n"; type.INT = [ ]; }];
    return.BOOL = [ ];
    exec = [ (ret input) ];
  };
  # a dotted attribute has its own scope, and punctuation cannot be shadowed
  receiver = { CF_SYM_KNOWN = [ "r" ]; };
  route =
    if schema.grammar.rules ? symbol_value
    then { symbol_value = [{ symbol_known = [ receiver ]; }]; }
    else { lvalue = [ receiver ]; };
  weight.term_dot_method = [{ "term '.' $@ method_name_cont" = [ route { static_attr = [{ WEIGHT = [ ]; }]; } ]; }];
  syntax = {
    function.route_cost = {
      args = [
        { name = "r"; type.ROUTE = [ ]; }
        { name = "weight"; type.INT = [ ]; }
        { name = "-"; type.INT = [ ]; }
      ];
      return.INT = [ ];
      exec = [ (ret { "term '-' term" = [ weight number ]; }) ];
    };
    function.defined = fn { constant = [{ FALSE = [ ]; }]; };
    filter.check_present.exec = [
      { command."IF term THEN cmd" = [ defined (exit "ACCEPT") ]; }
      { command = exit "REJECT"; }
    ];
  };
in
assert rejects (root.render { inherit syntax; });
assert rejects (root.render { syntax.function.defined = fn defined; });
inspect [{
  settings = base // {
    inherit syntax;
    order = [ "router-id" { protocol.device = "links"; } { syntax.function = "route_cost"; } { syntax.filter = "check_present"; } { syntax.function = "defined"; } ];
  };
}]
