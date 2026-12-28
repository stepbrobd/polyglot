{ lib, spec, identifier, spell, template, validTemplate }:
let
  inherit (lib) mkOption types;
  inherit (builtins) attrNames isAttrs isInt isList isString length;

  scalar = types.enum [ spec.scalar.name ];
  pair = xs: isList xs && length xs == 2;
  assignment = mkOption {
    type = types.addCheck types.raw pair;
    description = "A destination and an expression, in that order.";
  };
  command = finish:
    if finish == "return" then
      types.attrTag
        {
          assign = assignment;
          return = mkOption {
            type = types.raw;
            description = "The result expression.";
          };
        } else types.either (types.enum (attrNames spec.exits)) (types.attrTag { assign = assignment; });
  kinds = {
    parameters = _: types.listOf (types.submodule {
      options = {
        name = mkOption { type = identifier; description = "Parameter name."; };
        type = mkOption { type = scalar; description = "Parameter type."; };
      };
    });
    locals = _: types.attrsOf scalar;
    commands = arg: types.nonEmptyListOf (command arg.finish);
  };
  fields = builtins.filter (arg: kinds ? ${arg.kind});
  supports = args:
    let roles = map (arg: arg.kind) (fields args); in
    roles == [ ] || (
      builtins.elem "commands" roles && lib.allUnique roles
      && lib.all
        (a: a.kind != "commands" || a.finish == "return"
        || (a.finish == "decision" && spec.exits != { }))
        args
    );

  attribute = write: name:
    assert isString name && spec.attributes ? ${name} || throw "Unknown program attribute";
    assert !write || spec.attributes.${name}.writable || throw "Read-only attribute ${name}";
    name;
  tag = v:
    if isAttrs v && length (attrNames v) == 1 then builtins.head (attrNames v) else null;
  expression = initialized: value:
    let
      recurse = expression initialized;
      op = tag value;
      inherit (value) call;
      operands = value.${op};
      operator = spec.operators.${op};
    in
    if isInt value then
      assert spec.scalar.minimum <= value && value <= spec.scalar.maximum || throw "Program literal outside range";
      toString value
    else if isString value then
      assert initialized value || throw "Uninitialized local ${value}";
      spell value
    else if op == "attribute" then attribute false value.attribute
    else if op == "call" then
      assert isAttrs call && attrNames call == [ "args" "name" ]
        && identifier.check call.name && isList call.args || throw "Invalid program call";
      template spec.emit.call {
        name = spell call.name;
        args = lib.concatMapStringsSep spec.separator.call recurse call.args;
      }
    else
      assert op != null && spec.operators ? ${op} && pair operands || throw "Invalid binary expression";
      assert !operator.nonzero || builtins.elemAt operands 1 != 0 || throw "Zero divisor";
      template operator.emit {
        left = recurse (builtins.head operands);
        right = recurse (builtins.elemAt operands 1);
      };

  commands = params: locals: finish: statements:
    let
      names = params ++ locals;
      last = lib.last statements;
      writes = lib.imap1
        (index: stmt:
          assert stmt ? assign || throw "Only the last command can terminate a program";
          { inherit index; target = builtins.head stmt.assign; value = builtins.elemAt stmt.assign 1; })
        (lib.init statements);
      # listToAttrs keeps the first write, and a right-hand side can only see earlier writes
      firstWrite = builtins.listToAttrs (
        map (name: lib.nameValuePair name 0) params
        ++ map (w: lib.nameValuePair w.target w.index) (builtins.filter (w: isString w.target) writes)
      );
      read = index: expression
        (name:
          assert builtins.elem name names || throw "Unknown local ${name}";
          (firstWrite.${name} or index) < index);
      target = v:
        if tag v == "attribute" then attribute true v.attribute
        else if isString v && builtins.elem v names then spell v
        else throw "Invalid assignment destination";
      assign = w: template spec.emit.assign { target = target w.target; value = read w.index w.value; };
      terminal =
        if finish == "return" && last ? return then
          template spec.emit.return { value = read (length statements) last.return; }
        else if finish == "decision" && isString last then spec.exits.${last}
        else throw "Expected a final ${finish}";
    in
    assert statements != [ ] || throw "Empty program";
    assert lib.allUnique names || throw "Duplicate parameter or local";
    assert lib.all identifier.check names || throw "Invalid local name";
    assert lib.all (n: !(spec.attributes ? ${n})) names || throw "Local shadows a program attribute";
    lib.concatStringsSep spec.separator.statement (map assign writes ++ [ terminal ]);

  render = descriptors: args:
    let
      roles = builtins.listToAttrs (map (arg: lib.nameValuePair arg.kind arg) (fields descriptors));
      inputs = if roles ? parameters then args.${roles.parameters.name} else [ ];
      vars = if roles ? locals then args.${roles.locals.name} else [ ];
      declare = emit: { name, type }: template emit { name = spell name; inherit type; };
    in
    {
      parameters = lib.concatMapStringsSep spec.separator.parameter (declare spec.emit.parameter) inputs;
      locals = lib.concatMapStrings (declare spec.emit.local) vars;
      commands = commands (map (p: p.name) inputs) (map (v: v.name) vars) roles.commands.finish args.${roles.commands.name};
    };
in
assert !(spec.operators ? attribute || spec.operators ? call || spec.operators ? outPath || spec.operators ? __toString)
  && validTemplate [ "type" "name" ] spec.emit.parameter
  && validTemplate [ "type" "name" ] spec.emit.local
  && validTemplate [ "target" "value" ] spec.emit.assign
  && validTemplate [ "value" ] spec.emit.return
  && validTemplate [ "name" "args" ] spec.emit.call
  && lib.all (op: builtins.isBool (op.nonzero or null) && validTemplate [ "left" "right" ] op.emit)
  (builtins.attrValues spec.operators)
  || throw "Invalid program operator or template";
{
  inherit kinds supports render;
  defaults.parameters.default = [ ];
  defaults.locals.default = { };
}
