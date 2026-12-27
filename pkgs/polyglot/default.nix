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
      ./hosts
      ./lib
      ./readers
      ./theories
      ./test
    ];
  };

  env.DUNE_CACHE = "disabled";
  nativeBuildInputs = [ rocq-core ];
  buildInputs = [ rocq-core rocqPackages.stdlib cmdliner digestif ppx_blob re xmlm yojson ];
  nativeCheckInputs = [ pkgsFinal.bison ];
  checkInputs = [ alcotest qcheck-core qcheck-alcotest ];
  doCheck = true;
  postInstall = ''
    for host in bind bird; do
      driver="pkgs/polyglot/test/$host/check_$host.exe"
      dune build -p polyglot "$driver"
      install -Dm755 "_build/default/$driver" "$tests/bin/check_$host"
    done
  '';
  meta = {
    description = "Trying to speak many configuration languages";
    license = lib.licenses.mit;
    mainProgram = "polyglot";
  };
}
