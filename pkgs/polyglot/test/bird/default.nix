{ pkgsFinal, package, src, name }:
let
  withoutBgp = src.overrideAttrs (old: {
    configureFlags = old.configureFlags ++ [ "--with-protocols=static" ];
  });

  observer = package.overrideAttrs (_: {
    pname = "polyglot-${name}-observer";
    buildPhase = ''
      runHook preBuild
      cp ${./observe.c} test/observe.c
      cat ${./trace.c} >> conf/cf-lex.l
      make prepare
      substituteInPlace obj/conf/cf-parse.tab.c \
        --replace-fail 'YY_SYMBOL_PRINT ("Shifting", yytoken,' \
          'extern int trace; extern void trace_shift(int); if (trace) trace_shift(yychar); YY_SYMBOL_PRINT ("Shifting", yytoken,' \
        --replace-fail 'YY_REDUCE_PRINT (yyn);' \
          'YY_REDUCE_PRINT (yyn); if (trace) printf("r%d\n", yyn - 1);'
      make -j"$NIX_BUILD_CORES" tests_targets=obj/test/observe obj/test/observe
      runHook postBuild
    '';
    doCheck = false;
    installPhase = ''
      install -Dm755 obj/test/observe "$out/bin/bird-observe"
    '';
  });
in
{
  scope = "bgp";
  families = true;
  inputs = [ observer pkgsFinal.bison ];
  setup = ''
    diff -u ${../../backends/nix/presentations/bird/default.nix} "$out/bird.nix"
    diff -u ${../../backends/nix/presentations/bird/calls.nix} "$out/calls.nix"
    diff -u ${../../backends/nix/presentations/bird/names.nix} "$out/names.nix"
    profile=${name}
    staticSource=${withoutBgp}
    medExample=${../../../../examples/bird/import-med.json}
  '';
}
