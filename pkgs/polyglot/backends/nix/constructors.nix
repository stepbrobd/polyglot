{ lib, grammar, check, render, inputs }:
let
  # constructors produce ordinary tagged trees, including for epsilon and aliases
  token = symbol: grammar.tokens.${symbol} or null;
  # the types that the host states, by symbol and tag. A method can have several receivers
  signatures = lib.mapAttrs
    (_: group: lib.mapAttrs (_: map (s: removeAttrs s [ "symbol" "tag" "origin" ])) (lib.groupBy (s: s.tag) group))
    (lib.groupBy (s: s.symbol) (grammar.signatures or [ ]));
  normalize = value: lib.toLower (builtins.replaceStrings [ "_" ] [ "-" ] value);
  describe = name: rule:
    let
      args = builtins.filter (s: !(builtins.isString (token s))) rule.symbols;
      children = if args != [ ] && builtins.head args == name then builtins.tail args else args;
      fixed = builtins.filter (s: builtins.isString s && !(builtins.elem s [ "" "\n" ";" "," ]))
        (map token rule.symbols);
      words = builtins.filter (s: !(builtins.elem s [ "(" ")" "[" "]" "{" "}" ])) fixed;
      stem =
        if words != [ ] then lib.concatStringsSep "-" words
        else if fixed != [ ] then lib.concatStrings fixed
        else if children != [ ] then builtins.head children
        else if builtins.elem "\n" (map token rule.symbols) then "newline"
        else "empty";
    in
    {
      inherit args;
      tag = rule.tag or (lib.concatStringsSep " " rule.symbols);
      label = normalize stem;
    };
  choices = symbol: alternatives:
    let
      records = map (describe symbol) alternatives;
      grouped = lib.groupBy (info: info.label) records;
      signature = info:
        if builtins.length grouped.${info.label} == 1 then info.label
        else "${info.label}(${lib.concatMapStringsSep "," normalize info.args})";
      labels = lib.groupBy signature records;
      # reserve a disjoint namespace for alternatives with indistinguishable signatures
      name = info:
        let key = signature info; in
        if builtins.length labels.${key} == 1 && !(lib.hasPrefix "@" key) then key else "@${info.tag}";
    in
    builtins.listToAttrs (map
      (info: lib.nameValuePair (name info) ({
        inherit (info) tag args;
      } // lib.optionalAttrs (signatures ? ${symbol}.${info.tag}) {
        signature = builtins.head signatures.${symbol}.${info.tag};
      }))
      records);
  rules = lib.mapAttrs choices grammar.rules;
  # check one edge at a time so building a chain does not re-render each prefix
  constructor = { tag, args, ... }:
    lib.foldr
      (symbol: rest: children: input:
        let value = (inputs.${symbol} or lib.id) input; in
        builtins.seq (check symbol value) (rest (children ++ [ value ])))
      (children: { ${tag} = children; })
      args
      [ ];

  # recognize left folds with an empty base, a singleton base or both
  sequence = name: alternatives:
    let
      select = predicate: lib.findSingle (p: predicate p.symbols) null null alternatives;
      step = select (ss: ss != [ ] && builtins.head ss == name);
      append = describe name step;
      item = builtins.elemAt append.args 1;
      zero = select (ss: ss == [ ]);
      first = select (ss: ss == [ item ]);
      bases = builtins.filter (x: x != null) [ zero first ];
      single = rule: constructor (describe name rule);
    in
    if step == null || builtins.length append.args != 2 || item == name
      || bases == [ ] || builtins.length alternatives != 1 + builtins.length bases
    then null
    else values:
      assert builtins.isList values || throw "Expected a list for ${name}";
      if first != null && values != [ ] then
        builtins.foldl' (constructor append) (single first (builtins.head values)) (builtins.tail values)
      else if zero != null then builtins.foldl' (constructor append) (single zero) values
      else throw "Expected a nonempty ${name} list";
in
{
  inherit rules render signatures;
  build = lib.mapAttrs (_: lib.mapAttrs (_: constructor)) rules;
  list = lib.filterAttrs (_: f: f != null) (lib.mapAttrs sequence grammar.rules);
}
