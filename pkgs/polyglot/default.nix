{ lib
, pkgsFinal
, buildDunePackage
, rocq-core
, rocqPackages
, cmdliner
, digestif
, ppx_blob
, re
, xmlm
, yojson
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

  src = lib.fileset.toSource {
    root = ../../.;
    fileset = lib.fileset.unions [
      ../../dune-project
      ../../dune-workspace
      ./dune-project
      ./backends
      ./bin
      ./bindings
      # upstream probes and Nix integration tests run outside Dune
      (lib.fileset.fileFilter (f: !(f.hasExt "nix" || f.hasExt "c")) ./hosts)
      ./lib
      ./readers
      ./theories
      (lib.fileset.fileFilter (f: !(f.hasExt "nix" || f.hasExt "c")) ./test)
    ];
  };

  env.DUNE_CACHE = "disabled";

  nativeBuildInputs = [
    rocq-core
  ];

  buildInputs = [
    rocq-core
    rocqPackages.stdlib
    cmdliner
    digestif
    ppx_blob
    re
    xmlm
    yojson
  ];

  postInstall = ''
    for host in bind bird families; do
      driver="pkgs/polyglot/test/$host/check_$host.exe"
      dune build -p polyglot "$driver"
      install -Dm755 "_build/default/$driver" "$tests/bin/check_$host"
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
