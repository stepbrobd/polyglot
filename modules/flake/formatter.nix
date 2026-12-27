{
  perSystem = { pkgs, ... }: {
    formatter = pkgs.writeShellApplication {
      name = "formatter";

      runtimeInputs = with pkgs; [
        nixpkgs-fmt

        rocq-core

        ocamlPackages.ocaml
        ocamlPackages.dune
        ocamlPackages.ocamlformat
      ];

      text = ''
        nixpkgs-fmt .
        dune fmt
      '';
    };
  };
}
