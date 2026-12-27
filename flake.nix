{
  outputs = inputs: inputs.autopilot.lib.mkFlake
    {
      inherit inputs;
      autopilot = {
        parts.path = ./modules/flake;
        lib = {
          path = ./lib;
          extender = inputs.nixpkgs.lib;
          extensions = with inputs; [ autopilot.lib parts.lib ];
        };
        nixpkgs = {
          instances.pkgs = inputs.nixpkgs;
          overlays = [ inputs.self.overlays.default ];
        };
      };
    }
    { systems = import inputs.systems; };

  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
  inputs.systems.url = "github:nix-systems/triplet";
  inputs.parts.url = "github:hercules-ci/flake-parts";
  inputs.parts.inputs.nixpkgs-lib.follows = "nixpkgs";
  inputs.autopilot.url = "github:stepbrobd/autopilot";
  inputs.autopilot.inputs.nixpkgs.follows = "nixpkgs";
  inputs.autopilot.inputs.parts.follows = "parts";
  inputs.autopilot.inputs.systems.follows = "systems";
}
