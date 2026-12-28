{ lib
, pkgsFinal
, buildDunePackage
, rocq-core
, rocqPackages
, menhir
, cmdliner
, digestif
, ppx_blob
, re
, xmlm
, yojson
, zarith
, alcotest
, qcheck-core
, qcheck-alcotest
}:

buildDunePackage {
  pname = "polyglot";
  outputs = [ "out" "tests" ];
  version = with lib; pipe ./dune-project [
    readFile
    (match ".*\\(version ([^\n]+)\\).*")
    head
  ];

  src =
    let
      duneFiles = lib.fileset.fileFilter (f: !(lib.any f.hasExt [ "nix" "c" "go" "sh" "jq" ]));
    in
    lib.fileset.toSource {
      root = ../../.;
      fileset = lib.fileset.unions [
        ../../dune-project
        ../../dune-workspace
        ./dune-project
        ./backends
        ./bin
        ./bindings
        # upstream probes and Nix integration tests run outside Dune
        (duneFiles ./hosts)
        ./lib
        ./readers
        ./theories
        (duneFiles ./test)
      ];
    };

  env.DUNE_CACHE = "disabled";

  nativeBuildInputs = [
    menhir
    rocq-core
  ];

  buildInputs = [
    rocq-core
    rocqPackages.stdlib
    rocqPackages.stdpp
    cmdliner
    digestif
    ppx_blob
    re
    xmlm
    yojson
    zarith
  ];

  postInstall = ''
    for dir in pkgs/polyglot/test/*; do
      driver="check_''${dir##*/}"
      test -f "$dir/$driver.ml" || continue
      dune build -p polyglot "$dir/$driver.exe"
      install -Dm755 "_build/default/$dir/$driver.exe" "$tests/bin/$driver"
    done
  '';

  doCheck = true;

  nativeCheckInputs = [
    pkgsFinal.bison
  ];

  checkInputs = [
    alcotest
    qcheck-core
    qcheck-alcotest
  ];

  meta = {
    description = "Trying to speak many configuration languages";
    license = lib.licenses.mit;
    mainProgram = "polyglot";
  };
}
