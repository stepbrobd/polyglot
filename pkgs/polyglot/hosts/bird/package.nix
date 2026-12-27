{ lib, pkgsFinal, polyglot, bird }:

let
  name = "bird${lib.versions.major bird.version}";
  integration = import ../../test/integration.nix {
    inherit lib pkgsFinal polyglot name;
    host = "bird";
    scope = "bgp";
  };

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

  withoutBgp = prepared.overrideAttrs (old: {
    pname = "polyglot-${name}-static";
    configureFlags = old.configureFlags ++ [ "--with-protocols=static" ];
    installPhase = ''
      test -s proto/bgp/config.Y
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
  nativeBuildInputs = old.nativeBuildInputs ++ [ bird ];
  inherit (integration) installPhase;
  postInstall = ''
    test -s ${withoutBgp}
    # each named production is either cited or counted, including same-line alternatives
    rules=$(grep -Ec '<lhs>[A-Za-z_]' obj/conf/cf-parse.xml)
    jq -e --argjson rules "$rules" '
      ([.scopes[].forms[].origins[] | select(.column)] | unique | length) +
      ([.excluded[] | .count // 1] | add) == $rules
    ' "$out/schema.json"
    jq -e '
      .options["bgp.hold-time"].args[0].ranges == [[0,0],[3,65535]] and
      .options["bgp.error-wait-time"].origins[0].path == "proto/bgp/config.Y" and
      .coverage.bgp.direct == 5 and .coverage.bgp.enclosing == 1
    ' "$out/docs/options.json"

    # edit both the assembly and its source without changing the Bison report
    files=(proto/bgp/config.Y obj/conf/cf-parse.y)
    substituteInPlace "''${files[@]}" --replace-fail '$4<3' '$4<4'
    expectRejection "stale BIRD action for bgp_proto -> bgp_proto HOLD TIME"
    substituteInPlace "''${files[@]}" --replace-fail '$4<4' '$4<3' \
      --replace-fail 'error_delay_time_min = $5; BGP_CFG->error_delay_time_max = $7' \
                     'error_delay_time_min = $7; BGP_CFG->error_delay_time_max = $5'
    expectRejection "stale BIRD action for bgp_proto -> bgp_proto ERROR WAIT TIME"
  '';
})
