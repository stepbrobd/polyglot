{ lib, pkgsFinal, polyglot, bird }:

let
  name = "bird${lib.versions.major bird.version}";
  integration = import ../../test/integration.nix {
    inherit lib pkgsFinal polyglot name evidence;
    host = "bird";
    scope = "bgp";
  };

  observer = bird.overrideAttrs (_: {
    pname = "polyglot-${name}-observer";
    buildPhase = ''
      runHook preBuild
      cp ${../../test/bird/observe.c} test/observe.c
      make -j"$NIX_BUILD_CORES" tests_targets=obj/test/observe obj/test/observe
      runHook postBuild
    '';
    doCheck = false;
    installPhase = ''
      install -Dm755 obj/test/observe "$out/bin/bird-observe"
    '';
  });

  prepared = bird.overrideAttrs (old: {
    pname = "polyglot-${name}";
    nativeBuildInputs = old.nativeBuildInputs ++ integration.nativeBuildInputs;
    preConfigure = (old.preConfigure or "") + ''
      export BISONFLAGS="--xml=obj/conf/cf-parse.xml"
    '';
    buildPhase = ''
      runHook preBuild
      make prepare
      runHook postBuild
    '';
    doCheck = false;
    passthru = { };
    meta = {
      description = "Generated BIRD settings and their native configuration checks";
      inherit (bird.meta) platforms;
    };
  });

  # maintainers can inspect a release before the publishing recipe supports it
  evidence = prepared.overrideAttrs (_: {
    pname = "polyglot-${name}-evidence";
    installPhase = ''
      runHook preInstall
      polyglot inventory --host ${name} --source . > "$out"
      runHook postInstall
    '';
  });

  withoutBgp = prepared.overrideAttrs (old: {
    pname = "polyglot-${name}-static";
    configureFlags = old.configureFlags ++ [ "--with-protocols=static" ];
    installPhase = ''
      test -s proto/bgp/config.Y
      polyglot inventory --host ${name} --source . > evidence.json
      jq -e '(.features | index("bgp") == null) and
             any(.entries[]; .scope == "config") and
             all(.entries[]; .scope != "config" or (.name | startswith("bgp_proto ") | not))
      ' evidence.json
      if polyglot inspect --host bird --source . > /dev/null 2> rejection; then
        echo "accepted a build without BGP" >&2
        exit 1
      fi
      cat rejection
      grep -F 'BGP is unavailable' rejection > "$out"
    '';
  });
in
prepared.overrideAttrs (old: {
  passthru = { inherit evidence; };
  nativeBuildInputs = old.nativeBuildInputs ++ [ bird observer ];
  inherit (integration) installPhase;
  postInstall = ''
    test -s ${withoutBgp}
    # each named production is either cited or counted, including same-line alternatives
    rules=$(grep -Ec '<lhs>[A-Za-z_]' obj/conf/cf-parse.xml)
    jq -e --argjson rules "$rules" '
      (.features | index("bgp") != null) and
      ([.entries[] | select(.kind == "production") | .facts.count] | add) == $rules
    ' "$out/evidence.json"
    jq -e --argjson rules "$rules" '
      ([.scopes[].forms[].origins[] | select(.column)] | unique | length) +
      ([.excluded[] | .count // 1] | add) == $rules
    ' "$out/schema.json"
    jq -e '
      (.options["bgp.password"].trace.notice | contains("Nix store")) and
      .options["bgp.hold-time"].args[0].ranges == [[0,0],[3,65535]] and
      .options["bgp.send-hold-time"].args[0].ranges == [[0,2147483647]] and
      .options["bgp.allow-local-as"].args[0].ranges == [[0,2147483646]] and
      .options["bgp.error-wait-time"].origins[0].path == "proto/bgp/config.Y" and
      .options["root.function"].origins[0].path == "filter/config.Y" and
      .program.attributes.bgp_med == {optional:true, writable:true} and
      .options["bgp.disabled"].assigns == "disabled" and
      .options["bgp.disabled"].docs.relation == "direct" and
      (.coverage.bgp | .missing == 0 and (.direct + .enclosing == .forms)) and
      ([.options[] | select(.scope == "bgp" and .docs.relation == "enclosing")
         | select(all(.args[]; .kind != "block")) | .name] | sort)
      == ["bfd-graceful","direct","disable-rx","graceful-restart-aware","long-lived-graceful-restart-aware","start-delay-time"]
    ' "$out/docs/options.json"
    jq -e '
      any(.trace["bgp.local-as"].nixos.paths[]; . == ["services","bird","settings","protocol","bgp","<name>","local","as"]) and
      any(.trace["bgp.local-as"].nixos.paths[]; . == ["services","bird","settings","template","bgp","<name>","local","as"]) and
      .trace["bgp.hold-time"].access == "restricted" and
      .trace["bgp.hold-time"].typedness.value == "range_or_reference" and
      .trace["root.function"].verification == "Template.complete_spec"
    ' "$out/inventory.json"
    # require the definition only when the schema offers symbolic numbers
    jq 'del(.scopes.root.forms[] | select(.name == "define"))' "$out/schema.json" > missing.json
    if polyglot inspect --schema missing.json > /dev/null 2> rejection; then
      echo "accepted symbolic values without a definition" >&2
      exit 1
    fi
    grep -F 'missing BIRD scheduler input root.define' rejection
    jq '(.scopes.bgp.forms[].args[] | select(.kind == "integer_expr")) |=
      (.kind = "integer" | del(.max_length))' missing.json > literal.json
    polyglot diff literal.json "$out/schema.json" > additions.json
    jq -e 'any(.added[]; .kind == "form" and .scope == "root" and .name == "define")' additions.json

    jq '(.scopes.root.forms[] | select(.name == "router-id") | .args[0]) +=
      {kind:"integer_expr", max_length:64, ranges:[[0, 65535]]}' "$out/schema.json" > symbolic.json
    if polyglot inspect --schema symbolic.json > /dev/null 2> rejection; then
      echo "accepted an unresolved symbolic field" >&2
      exit 1
    fi
    grep -F 'unsupported BIRD integer reference in root.router-id' rejection

    invalidPlan() {
      jq "$1" "$out/schema.json" > invalid.json
      if polyglot generate --schema invalid.json --target nix --out "$TMPDIR/invalid" > /dev/null 2> rejection; then
        echo "accepted an invalid scheduler contract" >&2
        exit 1
      fi
      grep -F "$2" rejection
    }
    invalidPlan '.scopes.root.forms |= sort_by(.name != "protocol-bgp")' 'invalid BIRD declaration order'
    invalidPlan 'del(.scopes.channel.forms[] | select(.name == "table"))' 'missing BIRD scheduler input channel.table'
    invalidPlan '(.scopes.bgp.forms[] | select(.name == "ipv6")).cardinality = "many"' 'single BIRD setting at bgp.ipv6'
    invalidPlan '(.scopes.root.forms[] | select(.name == "protocol-bgp")) |=
      (.args += [{name:"updates",kind:"word"}] | .emit += [{arg:"updates"}])' 'Nix option collision'
    invalidPlan '(.scopes.bgp.forms[] | select(.name == "neighbor") | .args[0]) +=
      {kind:"symbol",targets:["root.define"],max_length:64}' 'unsupported BIRD symbol reference'

    # a saved schema can still render when it loses an assignment used by the query
    jq '(.scopes.bgp.forms[] | select(.name == "disabled")).assigns = "other"' "$out/schema.json" > changed.json
    polyglot generate --schema changed.json --target nix --out "$TMPDIR/changed"
    test ! -e "$TMPDIR/changed/resolve.nix"
    echo '{"scope":"root","items":[]}' > empty.json
    if polyglot resolve --schema changed.json --values empty.json 2> rejection; then
      echo "resolved a schema without the disabled assignment" >&2
      exit 1
    fi
    grep -F 'unsupported BIRD peer query schema' rejection

    jq '.scopes.channel.forms[1].args[0].tag = "function"' "$out/schema.json" > wrong-reference.json
    if polyglot generate --schema wrong-reference.json --target nix --out "$TMPDIR/bad" > /dev/null 2> rejection; then
      echo "accepted a function as a channel filter" >&2
      exit 1
    fi
    grep -F 'filter reference' rejection
    polyglot inspect --schema "$out/schema.json" --values ${../../../../examples/bird/import-med.json} > effects.json
    jq -e '
      .programs[0].direct_effects as $fn | .programs[1].direct_effects as $filter |
      $fn[0].write.local == "total_med" and
      $fn[1].accesses == [{read:{local:"total_med"}},{read:{attribute:"bgp_med"},optional:true}] and
      $fn[2].return == "int" and
      $filter[0] == {accesses:[{call:"adjusted_med"}],write:{attribute:"bgp_med"}} and
      $filter[1].decision == "accept"
    ' effects.json
    substituteInPlace filter/f-inst.c --replace-fail 'v1.val.i / v2.val.i' 'v2.val.i / v1.val.i'
    expectRejection "filter/f-inst.c section INST(FI_DIVIDE"
    substituteInPlace filter/f-inst.c --replace-fail 'v2.val.i / v1.val.i' 'v1.val.i / v2.val.i'

    ${lib.optionalString (name == "bird3") ''
      cp proto/bgp/bgp.c "$TMPDIR/bgp.c"
      sed -i '/bgp_register_attrs();/d' proto/bgp/bgp.c
      expectRejection "proto/bgp/bgp.c section void bgp_build(void)"
      mv "$TMPDIR/bgp.c" proto/bgp/bgp.c
    ''}
    cp lib/ip.h "$TMPDIR/ip.h"
    substituteInPlace lib/ip.h --replace-fail '#define ipa_nonzero(x) ip6_nonzero(x)' '#define ipa_nonzero(x) ipa_nonzero2(x)'
    expectRejection "lib/ip.h section #define ipa_nonzero"
    mv "$TMPDIR/ip.h" lib/ip.h
    cp nest/rt-table.c "$TMPDIR/rt-table.c"
    substituteInPlace nest/rt-table.c --replace-fail '"master4"' '"primary4"'
    expectRejection "nest/rt-table.c section"
    mv "$TMPDIR/rt-table.c" nest/rt-table.c

    cp proto/bgp/bgp.c "$TMPDIR/bgp.c"
    substituteInPlace proto/bgp/bgp.c --replace-fail 'internal ? 64 : 0' 'internal ? 32 : 0'
    expectRejection "proto/bgp/bgp.c section if (!cf->remote_as"
    mv "$TMPDIR/bgp.c" proto/bgp/bgp.c

    cp nest/proto.c "$TMPDIR/proto.c"
    substituteInPlace nest/proto.c --replace-fail 'dest->protocol != src->protocol' 'dest->protocol == src->protocol'
    expectRejection "nest/proto.c section proto_copy_config"
    mv "$TMPDIR/proto.c" nest/proto.c

    substituteInPlace proto/bgp/bgp.h --replace-fail 'int send_hold_time;' 'uint send_hold_time;'
    expectRejection "proto/bgp/bgp.h section int send_hold_time;"
    polyglot inventory --host ${name} --source . > changed.json
    polyglot diff "$out/evidence.json" changed.json > changes.json
    jq -e '(.changed | map(.name)) == ["proto/bgp/bgp.h"]' changes.json
    substituteInPlace proto/bgp/bgp.h --replace-fail 'uint send_hold_time;' 'int send_hold_time;'
    substituteInPlace proto/bgp/attrs.c --replace-fail 'allow_local_as + 1' 'allow_local_as + 2'
    expectRejection "proto/bgp/attrs.c section int num = p->cf->allow_local_as"
    substituteInPlace proto/bgp/attrs.c --replace-fail 'allow_local_as + 2' 'allow_local_as + 1'

    # a new production acquires a field and documentation without a recipe case
    files=(proto/bgp/config.Y obj/conf/cf-parse.y)
    passive="bgp_proto PASSIVE bool ';' { BGP_CFG->passive = \$3; }"
    extended="$passive | bgp_proto ENABLE PASSIVE bool ';' { BGP_CFG->passive = \$4; }"
    substituteInPlace "''${files[@]}" --replace-fail "$passive" "$extended"
    cp obj/conf/cf-parse.xml "$TMPDIR/original.xml"
    bison --xml=obj/conf/cf-parse.xml --output=obj/conf/cf-parse.c obj/conf/cf-parse.y
    polyglot generate --host ${name} --source . --target docs --out "$TMPDIR/extended"
    jq -e '
      .options["bgp.enable-passive"] |
      .args[0].kind == "boolean" and .docs.relation == "enclosing" and
      any(.trace.nixos.paths[]; . == ["services","bird","settings","protocol","bgp","<name>","enable-passive"])
    ' "$TMPDIR/extended/options.json"
    mv "$TMPDIR/original.xml" obj/conf/cf-parse.xml
    substituteInPlace "''${files[@]}" --replace-fail "$extended" "$passive"

    # edit both the assembly and its source without changing the Bison report
    substituteInPlace "''${files[@]}" --replace-fail 'rr_client = $4;' 'rr_client = !$4;'
    expectRejection "stale BIRD action for bgp_proto -> bgp_proto RR CLIENT"
    substituteInPlace "''${files[@]}" --replace-fail 'rr_client = !$4;' 'rs_client = $4;'
    polyglot inspect --host ${name} --source . > redirected.json
    polyglot diff "$out/inventory.json" redirected.json > changes.json
    jq -e 'any(.changed[]; .name == "rr-client" and .before.facts.assigns == "rr_client"
      and .after.facts.assigns == "rs_client")' changes.json
    sed -i '/RR CLIENT bool/s/rs_client = /rr_client = /' "''${files[@]}"
    substituteInPlace "''${files[@]}" --replace-fail '$4<3' '$4<4'
    expectRejection "stale BIRD action for bgp_proto -> bgp_proto HOLD TIME"
    polyglot inventory --host ${name} --source . > changed.json
    polyglot diff "$out/evidence.json" changed.json > changes.json
    jq -e '
      .added == [] and .removed == [] and (.changed | length == 1) and
      (.changed[0].name | startswith("bgp_proto -> bgp_proto HOLD TIME ")) and
      (.changed[0] | .before.facts.actions != .after.facts.actions)
    ' changes.json
    substituteInPlace "''${files[@]}" --replace-fail '$4<4' '$4<3' \
      --replace-fail 'error_delay_time_min = $5; BGP_CFG->error_delay_time_max = $7' \
                     'error_delay_time_min = $7; BGP_CFG->error_delay_time_max = $5'
    expectRejection "stale BIRD action for bgp_proto -> bgp_proto ERROR WAIT TIME"

    sed -i '/{ "hold", HOLD },/d' obj/conf/keywords.h
    if polyglot inventory --host ${name} --source . > /dev/null 2> rejection; then
      echo "missing keyword passed inventory" >&2
      exit 1
    fi
    grep -F HOLD rejection
  '';
})
