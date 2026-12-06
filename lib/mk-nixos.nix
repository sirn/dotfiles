{
  inputs,
  nixpkgs,
  overlays,
  nixpkgsConfig,
  stateVersion,
  mkMicroVM,
  mkHomeManagerModule,
  modules,
}:
{
  username ? "sirn",
  system ? "x86_64-linux",
  homeDirectory ? "/home/${username}",
  extraModules ? [ ],
  extraHomeModules ? [ ],
}:
let
  nixosConfig = modules.nixos.config;
in
nixpkgs.lib.nixosSystem {
  inherit system;

  specialArgs = {
    inherit (inputs) nixos-hardware microvm nixvirt;
    inherit mkMicroVM nixosConfig;
  };

  modules = [
    {
      nixpkgs.overlays = overlays;
      nixpkgs.config = nixpkgsConfig;
      system.stateVersion = stateVersion;
    }

    # NixOS modules
    inputs.microvm.nixosModules.host
    inputs.nixvirt.nixosModules.default
    inputs.sops-nix.nixosModules.sops

    # Configurations
    ../nixos/modules

    # Home Manager
    inputs.home-manager.nixosModules.home-manager
    (mkHomeManagerModule { inherit username homeDirectory extraHomeModules; })
  ]
  ++ extraModules;
}
