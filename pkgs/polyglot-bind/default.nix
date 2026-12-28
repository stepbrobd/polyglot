{ lib, pkgsFinal, polyglot }:

let
  inherit (pkgsFinal) bind;
  src = pkgsFinal.applyPatches {
    inherit (bind) src;
    patches = bind.patches or [ ];
  };
  probe = ../polyglot/hosts/bind/probe;
  descriptors = pkgsFinal.runCommandCC "bind-${bind.version}-descriptors.json"
    {
      # isc/buffer.h includes the headers used by the BIND build
      buildInputs = [ bind.dev bind.lib ] ++ bind.buildInputs;
      nativeBuildInputs = [ bind pkgsFinal.jq ];
    } ''
    # the installed BIND headers omit the configure results for libc string functions
    flags=(-std=gnu11 ${lib.optionalString pkgsFinal.stdenv.hostPlatform.isDarwin "-DHAVE_STRLCPY -DHAVE_STRLCAT"})
    $CC "''${flags[@]}" ${probe}/descriptors.c -lisccfg -o descriptors
    $CC "''${flags[@]}" ${probe}/ports.c -lisccfg -lisc -o ports
    version=$(named-checkconf -v)
    test "$version" = "${bind.version}"
    ./descriptors > clauses.tsv
    mapfile -t names < <(awk -F'"' '/tresult = check_port\(options, logctx, "/ {print $2}' ${src}/lib/isccfg/check.c)
    ./ports "''${names[@]}" > ports.tsv
    (cd ${src} && sha256sum lib/isccfg/{check.c,parser.c,namedconf.c,include/isccfg/{check,grammar}.h} \
      lib/isc/{lex.c,parseint.c,include/isc/lex.h} bin/named/{config,server}.c) > sources
    jq -Rn --arg version "$version" --rawfile sources sources --rawfile ports ports.tsv \
      -f ${probe}/descriptors.jq clauses.tsv > "$out"
  '';
in
import ../polyglot/test/integration.nix {
  inherit lib pkgsFinal polyglot descriptors src;
  host = "bind";
  package = bind;
  scope = "zone.primary";
  nativeInstallCheckInputs = [ pkgsFinal.python3 ];
  postInstallCheck = ''
    source ${../polyglot/test/bind/check.sh}
  '';
}
