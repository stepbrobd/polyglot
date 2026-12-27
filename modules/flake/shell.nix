{
  perSystem = { config, pkgs, ... }: {
    devShells.default = pkgs.mkShell {
      inputsFrom = [
        config.legacyPackages.polyglot
      ];

      packages = with pkgs; [
        nixpkgs-fmt

        ocamlPackages.ocaml-lsp
        ocamlPackages.ocamlformat
        ocamlPackages.utop
      ];
    };
  };
}
