{ base, schema, root, inspect, rejects }:
let
  ret = value: { cmd = [{ "RETURN term ';'" = [ value ]; }]; };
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
  settings = {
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
      { cmd = [{ "IF term THEN cmd" = [ defined (exit "ACCEPT") ]; }]; }
      { cmd = [ (exit "REJECT") ]; }
    ];
  };
in
assert rejects (root.render settings);
assert rejects (root.render { function.defined = fn defined; });
inspect [{
  settings = base // settings // {
    order = [ "router-id" { protocol.device = "links"; } { function = "route_cost"; } { filter = "check_present"; } { function = "defined"; } ];
  };
}]
