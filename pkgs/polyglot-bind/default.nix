{ lib, pkgsFinal, polyglot }:

let
  inherit (pkgsFinal) bind;
  descriptors = pkgsFinal.runCommandCC "bind-${bind.version}-descriptors.json"
    {
      buildInputs = [ bind.dev bind.lib ];
      nativeBuildInputs = [ bind pkgsFinal.jq ];
    } ''
    # the installed BIND headers omit the configure results for libc string functions
    $CC -std=gnu11 ${lib.optionalString pkgsFinal.stdenv.hostPlatform.isDarwin "-DHAVE_STRLCPY -DHAVE_STRLCAT"} \
      ${../polyglot/hosts/bind/probe/descriptors.c} -lisccfg -o descriptors
    version=$(named-checkconf -v)
    test "$version" = "${bind.version}"
    ./descriptors > clauses.tsv
    jq -Rn --arg version "$version" '
      def descriptor:
        split("\t") as $d |
        {name: $d[1], type: $d[3], codec: $d[4], syntax: $d[6], choices: $d[7:],
         fields: [range($d[5] | tonumber) | input | descriptor]};
      {version: $version, clauses: [
        inputs | split("\t") as $d |
        {scope: $d[0], flags: ($d[2] | split(","))} + descriptor
      ]}
    ' clauses.tsv > "$out"
  '';
  fromRelease = attrs: pkgsFinal.stdenvNoCC.mkDerivation ({
    inherit (bind) version src;
    patches = bind.patches or [ ];
    dontConfigure = true;
    dontBuild = true;
  } // attrs);
  inventory = "polyglot inventory --host bind --source .";
  evidence = fromRelease {
    pname = "polyglot-bind-evidence";
    nativeBuildInputs = [ polyglot ];
    installPhase = ''
      runHook preInstall
      ${inventory} --descriptors ${descriptors} > "$out"
      runHook postInstall
    '';
  };
  integration = import ../polyglot/test/integration.nix {
    inherit lib pkgsFinal polyglot descriptors;
    host = "bind";
    scope = "zone.primary";
  };
in
fromRelease {
  pname = "polyglot-bind";
  # inspect a candidate build before the publishing recipe supports it
  passthru = { inherit descriptors evidence; };
  nativeBuildInputs = integration.nativeBuildInputs ++ [ bind pkgsFinal.python3 ];
  inherit (integration) installPhase;

  postInstall = ''
    cp ${descriptors} "$out/descriptors.json"
    digest=$(jq -er '.files["descriptors.json"]' "$out/schema.json")
    echo "$digest  $out/descriptors.json" | sha256sum --check
    ${inventory} --descriptors "$out/descriptors.json" > "$out/evidence.json"
    diff -u ${evidence} "$out/evidence.json"
    jq -e '
      def names($scope; $reason):
        [.entries[] | select(.scope == $scope and .facts.discrepancy == $reason) | .name] | sort;
      def clause($scope; $name):
        .entries[] | select(.scope == $scope and .name == $name) | .facts.descriptor;
      ([.entries[] | select(.scope | startswith("zone.")) | .scope] | unique | length) == 9 and
      (clause("named"; "acl").fields | map(.codec)) == ["string", "aml"] and
      (clause("view"; "zone").fields | map(.codec)) == ["string", "other", "zone-map"] and
      clause("view"; "match-clients").codec == "aml" and
      clause("zone.primary"; "file").codec == "quoted" and
      clause("options"; "port").codec == "uint32" and
      clause("options"; "recursion").codec == "boolean" and
      clause("options"; "check-names").flags == ["multi"] and
      clause("zone.primary"; "check-names").choices == ["fail", "warn", "ignore"] and
      names("named"; "hidden") == ["masters", "parental-agents", "primaries", "zone"] and
      (names("options"; "build-enabled") | index("dnstap-identity") != null) and
      names("options"; "build-disabled") == ["geoip-directory", "lmdb-mapsize"]
    ' "$out/evidence.json"

    # exercise both directions of the build discrepancy and one hidden top-level form
    echo 'primaries upstreams { 192.0.2.1; }; options { dnstap-identity "edge"; };' > "$TMPDIR/enabled.conf"
    named-checkconf -p "$TMPDIR/enabled.conf" > "$TMPDIR/normalized"
    grep -F 'primaries "upstreams"' "$TMPDIR/normalized"
    grep -F 'dnstap-identity "edge";' "$TMPDIR/normalized"
    echo 'options { geoip-directory none; };' > "$TMPDIR/disabled.conf"
    if named-checkconf "$TMPDIR/disabled.conf" > "$TMPDIR/rejected" 2>&1; then
      echo "accepted geoip-directory despite the disabled descriptor" >&2
      exit 1
    fi
    grep -F "option 'geoip-directory' was not enabled at compile time" "$TMPDIR/rejected"

    jq 'del(.clauses[] | select(.scope == "options" and .name == "recursion"))' \
      "$out/descriptors.json" > "$TMPDIR/dropped.json"
    if ${inventory} --descriptors "$TMPDIR/dropped.json" \
      > /dev/null 2> "$TMPDIR/rejected"; then
      echo "accepted a descriptor list missing options.recursion" >&2
      exit 1
    fi
    grep -F recursion "$TMPDIR/rejected"

    # compare all direct names with the upstream converter, including exclusions
    compareNames() {
      python3 doc/misc/parsegrammar.py "doc/misc/$1" \
        | jq --arg key "$2" '.[$key]._mapbody | keys' > "$TMPDIR/upstream"
      jq --arg key "$3" --arg file "doc/misc/$1" '
        [(.scopes[$key].forms[] | select(.origins[0].path == $file) | .name), (.excluded[] | select(.scope == $key and .origin.path == $file) | .name)] | sort
      ' "$out/schema.json" > "$TMPDIR/discovered"
      diff -u "$TMPDIR/upstream" "$TMPDIR/discovered"
    }
    compareNames options options options
    compareNames options view view
    for file in doc/misc/*.zoneopt; do
      kind=$(basename "$file" .zoneopt)
      compareNames "$kind.zoneopt" zone "zone.$kind"
    done
    jq -e '
      def zones($root):
        [.scopes[$root].forms[] | select(.origins[0].path | endswith(".zoneopt")) |
         .name == ("zone-" + (.origins[0].path | split("/")[-1] | rtrimstr(".zoneopt")))];
      all(zones("named")[],zones("view")[]; .) and
      (zones("named")|length) == 8 and (zones("view")|length) == 9 and
      ([.excluded[] | select(.reason == "not configured")] | length) == 8 and
      ([.excluded[] | select(.reason == "ancient")] | length) == 109 and
      ([.excluded[] | select(.reason == "hidden registration")] | length) == 7
    ' "$out/schema.json"
    jq -e '
      .options["options.check-names"] as $o | .options["zone.primary.check-names"] as $z |
      $o.docs.anchor == $z.docs.anchor and $o.source != $z.source and
      ($o.args | length) == 2 and ($z.args | length) == 1 and
      .coverage.options.direct == 188 and .coverage["zone.primary"].direct == 47 and
      .options["options.forward"].trace.nixos.status == "delegated" and
      .options["zone.primary.check-names"].trace.nixos.status == "generated" and
      (.options["zone.primary.file"].trace.nixos.paths | length) == 2 and
      ([.excluded[] | select(.nixos.status == "delegated") | .name] | sort) ==
      ["directory"]
    ' "$out/docs/options.json"

    rejectPortEdit() {
      cp "$1" "$TMPDIR/original"
      substituteInPlace "$1" --replace-fail "$2" "$3"
      expectRejection "$1: stale options.port"
      mv "$TMPDIR/original" "$1"
    }
    rejectPortEdit lib/isccfg/check.c \
      'if (cfg_obj_asuint32(portobj) >= UINT16_MAX)' 'if (cfg_obj_asuint32(portobj) > UINT16_MAX)'
    rejectPortEdit lib/isccfg/parser.c \
      'pctx->line = isc_lex_getsourceline(pctx->lexer);' \
      'pctx->line = isc_lex_getsourceline(pctx->lexer); pctx->token.value.as_ulong &= 255;'
    rejectPortEdit lib/isc/lex.c 'tokenp->value.as_ulong =' 'tokenp->value.as_ulong = (uint8_t)'
    rejectPortEdit lib/isc/parseint.c '*uip = r;' '*uip = (uint8_t)r;'
    substituteInPlace bin/named/server.c --replace-fail 'if (val > UINT16_MAX)' 'if (val >= UINT16_MAX)'
    expectRejection 'bin/named/server.c: stale port check'
  '';

  meta = {
    description = "Generated BIND settings and their native configuration checks";
    inherit (bind.meta) platforms;
  };
}
