{ base, lib, root, rejects }:
let
  number = { constant = [{ NUM = [ "1" ]; }]; };
  symbol = name: { symbol_known = [{ CF_SYM_KNOWN = [ name ]; }]; };
  known = name:
    if lib.any (rule: rule.symbols == [ "lvalue" ]) root.schema.grammar.rules.term
    then { lvalue = [{ CF_SYM_KNOWN = [ name ]; }]; }
    else { symbol_value = [ (symbol name) ]; };
  returning = value: { return.INT = [ ]; exec = [{ command."RETURN term ';'" = [ value ]; }]; };
  evaluate = settings: order: root.eval [
    { settings = base; }
    settings
    { settings.order = lib.mkIf (order != null) ([ "router-id" { protocol.device = "links"; } ] ++ order); }
  ];

  # the second declaration of each pair uses the first
  pairs = {
    constant = {
      settings.settings.syntax.define = { later = number; early = known "later"; };
      order = [{ syntax.define = "later"; } { syntax.define = "early"; }];
    };
    typed = {
      settings.settings = { define.later = 1; syntax.define.early = known "later"; };
      order = [{ define = "later"; } { syntax.define = "early"; }];
    };
    quoted = {
      settings.settings = { define."later-1" = 1; syntax.define.early = known "'later-1'"; };
      order = [{ define = "later-1"; } { syntax.define = "early"; }];
    };
    call = {
      settings = { config, ... }: {
        settings.syntax.function = {
          later = returning number;
          early = returning (config.settings.syntax.function.later { });
        };
      };
      order = [{ syntax.function = "later"; } { syntax.function = "early"; }];
    };
    body = {
      settings.settings = {
        define.later = 1;
        template.static.early_routes.ipv4.statements = [{ channel_item_ = [{ "PREFERENCE expr" = [{ conf_expr = [ (symbol "later") ]; }]; }]; }];
      };
      order = [{ define = "later"; } { template.static = "early_routes"; }];
    };
  };
  # a local name hides a declaration with either order
  hidden = {
    settings.settings = {
      define.local = 1;
      syntax.function.early = returning (known "local") // { args = [{ name = "local"; type.INT = [ ]; }]; };
    };
    order = [{ define = "local"; } { syntax.function = "early"; }];
  };
  # a block binds the name of another function. The global name is still visible after
  # the block, unless that function calls this one
  shadowing = binder: name: calls: { config, ... }:
    let inherit (config.settings.syntax) function; in {
      settings.syntax.function = {
        ${binder} = returning number // {
          exec = [
            { command."IF term THEN cmd" = [{ constant = [{ TRUE = [ ]; }]; } (block [ (bind name) (give (known name)) ])]; }
            { command."RETURN term ';'" = [ (if calls then number else function.${name} { }) ]; }
          ];
        };
        ${name} = returning (if calls then function.${binder} { } else number);
      };
    };
  shadowed = modules: evaluate { imports = modules; } null;
  before = shadowing "early" "later" false;
  after = shadowing "early" "later" true;
  # one name that cannot come first does not affect the others
  mixed = [ before (shadowing "caller" "nested" true) ];
  give = value: { cmd = [{ "RETURN term ';'" = [ value ]; }]; };
  bind = name: { var = [{ "type symbol '=' term ';'" = [{ INT = [ ]; } { CF_SYM_UNDEFINED = [ name ]; } number]; }]; };
  block = body:
    let commands.cmds_int = [ (root.syntax.list.cmds_int (map (cmd: { cmd_var = [ cmd ]; }) body)) ]; in
    if root.schema.grammar.rules ? cmds_scoped then { "'{' cmds_scoped '}'" = [{ "$@ cmds" = [ commands ]; }]; }
    else { "'{' $@ cmds $@ '}'" = [ commands ]; };
  functions = document: map (item: item.args.name) (builtins.filter (item: item.form == "root.syntax-function") document.items);
  documents = { settings, order }: {
    sorted = (evaluate settings null).document;
    given = (evaluate settings order).document;
  };
  recursive = {
    define.self = known "self";
    function = { first = returning (known "second"); second = returning (known "first"); };
  };
in
assert lib.all ({ settings, order }: rejects (evaluate settings (lib.reverseList order)).document) (builtins.attrValues pairs);
assert lib.all (syntax: rejects (evaluate { settings = { inherit syntax; }; } null).document) [
  { inherit (recursive) define; }
  { inherit (recursive) function; }
];
assert functions (shadowed [ before ]).document == [ "later" "early" ];
assert functions (shadowed [ after ]).document == [ "early" "later" ];
assert functions (shadowed mixed).document == [ "caller" "later" "early" "nested" ];
assert rejects (evaluate { settings.protocol.static.disabled = { ipv4 = { }; disabled = true; }; } null).document;
{
  ordered = lib.mapAttrs (_: documents) pairs;
  self = known "self";
  hidden = [
    (evaluate hidden.settings hidden.order).document
    (evaluate hidden.settings (lib.reverseList hidden.order)).document
    (shadowed [ before ]).document
    (shadowed [ after ]).document
    (shadowed mixed).document
  ];
  named = (evaluate { settings.protocol.static.idle = { ipv4 = { }; disabled = true; }; } null).document;
}
