{ lib, pkgsFinal, polyglot }:

let
  inherit (pkgsFinal) bind;
  integration = import ../polyglot/test/integration.nix {
    inherit lib pkgsFinal polyglot;
    host = "bind";
    scope = "zone.primary";
  };
in
pkgsFinal.stdenvNoCC.mkDerivation {
  pname = "polyglot-bind";
  inherit (bind) version src;
  nativeBuildInputs = integration.nativeBuildInputs ++ [ bind pkgsFinal.python3 ];
  dontConfigure = true;
  dontBuild = true;
  inherit (integration) installPhase;

  postInstall = ''
    # compare all direct names with the upstream converter, including exclusions
    compareNames() {
      python3 doc/misc/parsegrammar.py "doc/misc/$1" \
        | jq --arg key "$2" '.[$key]._mapbody | keys' > "$TMPDIR/upstream"
      jq --arg key "$3" '
        [.scopes[$key].forms[].name, (.excluded[] | select(.scope == $key) | .name)] | sort
      ' "$out/schema.json" > "$TMPDIR/discovered"
      diff -u "$TMPDIR/upstream" "$TMPDIR/discovered"
    }
    compareNames options options options
    compareNames primary.zoneopt zone zone.primary
    jq -e '[.excluded[] | select(.reason == "not configured")] | length == 14' "$out/schema.json"
    jq -e '
      .options["options.check-names"] as $o | .options["zone.primary.check-names"] as $z |
      $o.docs.anchor == $z.docs.anchor and $o.source != $z.source and
      ($o.args | length) == 2 and ($z.args | length) == 1 and
      .coverage.options.direct == 5 and .coverage["zone.primary"].direct == 1
    ' "$out/docs/options.json"

    substituteInPlace lib/isccfg/check.c \
      --replace-fail 'cfg_obj_asuint32(portobj) >= UINT16_MAX' 'cfg_obj_asuint32(portobj) > UINT16_MAX'
    expectRejection "stale options.port"
  '';

  meta = {
    description = "Generated BIND settings and their native configuration checks";
    inherit (bind.meta) platforms;
  };
}
