{ lib, schema, spell, list }:
let
  curry = parameters: apply:
    if parameters == [ ] then empty:
      assert empty == { } || throw "Call a parameterless BIRD declaration with { }";
      apply [ ]
    else lib.foldr (_: next: args: value: next (args ++ [ value ])) apply parameters [ ];

  filter = {
    apply = name: _: curry [ ] (_: { filter = name; });
    description = "Apply a merged filter to `{ }` for a channel policy reference.";
  };

  select = name: match: lib.findSingle match
    (throw "Missing BIRD application production in ${name}")
    (throw "Ambiguous BIRD application production in ${name}")
    schema.grammar.rules.${name};
  tag = rule: rule.tag or (lib.concatStringsSep " " rule.symbols);
  branch = name: symbols: children: {
    ${tag (select name (p: p.symbols == symbols))} = children;
  };
  prefix = select "function_call" (p: builtins.elem p.symbols [
    [ "symbol_known" "'('" "var_list" "')'" ]
    [ "CF_SYM_KNOWN" "'('" "var_list" "')'" ]
  ]);
  wrapped = builtins.head prefix.symbols == "symbol_known";
  known = tag (select "symbol_known" (p: p.symbols == [ "CF_SYM_KNOWN" ]));
  reference = tree:
    if !(tree ? ${tag prefix}) then null else
    let
      target = builtins.head tree.${tag prefix};
      text = if wrapped then builtins.head target.${known} else target;
      quoted = builtins.match "'(.*)'" text;
    in
    if wrapped && !(target ? ${known}) then null
    else if quoted == null then text else builtins.head quoted;
  call = name: args:
    let
      target = if wrapped then { ${known} = [ (spell name) ]; } else spell name;
      arguments = branch "var_list" [ "var_list_r" ] [ (list.var_list_r args) ];
    in
    branch "term" [ "function_call" ] [{ ${tag prefix} = [ target arguments ]; }];
  # a call used as a statement drops the term wrapper and its result
  term = tag (select "term" (p: p.symbols == [ "function_call" ]));
  direct = lib.any (p: tag p == term) schema.grammar.rules.function_call;
in
{
  inputs.function_call = value:
    if !direct && builtins.isAttrs value && builtins.attrNames value == [ term ] then
      assert builtins.isList value.${term} && builtins.length value.${term} == 1;
      builtins.head value.${term}
    else value;
  forms = {
    "root.function" = {
      apply = name: self: curry self.args (args: { call = { inherit name args; }; });
      description = "Call a merged declaration with one Nix argument per parameter, or `{ }` for no parameters. The result is a checked program expression.";
    };
    "root.syntax-function" = {
      inherit reference;
      apply = name: self: curry (lib.defaultTo [ ] self.args) (call name);
      description = "Call a merged declaration with one term tree per parameter, or `{ }` for no parameters. The result is a term tree.";
    };
    "root.filter" = filter;
    "root.syntax-filter" = filter;
  };
}
