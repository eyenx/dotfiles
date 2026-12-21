{
  description = "eyenx NixOS Configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";
    nixpkgs-main.url = "github:nixos/nixpkgs";
    nixpkgs-25-05.url = "github:NixOS/nixpkgs/nixos-25.05";
    nix-index-database.url = "github:nix-community/nix-index-database";
    #    nix-index-database.inputs.nixpkgs.follows = "nixpkgs-unstable";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    impermanence = {
      url = "github:nix-community/impermanence";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixos-hw = {
      url = "github:NixOS/nixos-hardware/master";
    };

    niri-scratchpad = {
      url = "github:argosnothing/niri-scratchpad-rs";
    };

    nixos-private = {
      url = "git+ssh://git@github.com/eyenx/nixos-private.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };

  };
  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-unstable,
      nixpkgs-main,
      home-manager,
      impermanence,
      sops-nix,
      nixos-private,
      nix-index-database,
      ...
    }@inputs:
    let
      inherit (self) outputs;
      forAllSystems = nixpkgs.lib.genAttrs [ "x86_64-linux" ];
      lib =
        system:
        nixpkgs.lib.recursiveUpdate (import ./lib {
          pkgs = nixpkgs.legacyPackages.${system};
          lib = nixpkgs.lib;
        }) nixpkgs.lib;

      modules = [
        (
          {
            inputs,
            outputs,
            lib,
            config,
            pkgs,
            ...
          }:
          {
            nixpkgs = {
              overlays = [
                (import ./overlays { inherit inputs pkgs; }).additions
                (import ./overlays { inherit inputs pkgs; }).unstable-packages
                (import ./overlays { inherit inputs pkgs; }).force-latest
                (import ./overlays { inherit inputs pkgs; }).niri-scratchpad
              ];
            };
          }
        )
        sops-nix.nixosModules.sops
        impermanence.nixosModule
        home-manager.nixosModules.home-manager
        nixos-private.nixosModules.default
        nix-index-database.nixosModules.default
        ./modules
      ];
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          rawModules = [ ./modules ];
        in
        (import ./pkgs { inherit pkgs; })
      );
      formatter = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        pkgs.nixfmt
      );

      # checks?

      # overlays
      overlays = import ./overlays { inherit inputs; };

      nixosConfigurations = {
        zelus = nixpkgs.lib.nixosSystem {
          specialArgs = {
            inherit inputs outputs;
            lib = lib "x86_64-linux";
          };
          modules = modules ++ [ ./hosts/zelus/default.nix ];
        };
      };
    };
}
