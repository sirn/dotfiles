{
  inputs,
  nixpkgs,
  overlays,
  nixpkgsConfig,
  stateVersion,
}:
let
  modules = import ./modules.nix { inherit (nixpkgs) lib; };

  mkMicroVM = import ./mk-microvm.nix {
    inherit (inputs)
      microvm
      home-manager
      direnv-op
      sops-nix
      niri
      nix-index-database
      noctalia
      rex
      ;
    inherit overlays stateVersion modules;
  };

  hmBuilders = import ./mk-home-manager.nix {
    inherit
      inputs
      nixpkgs
      overlays
      nixpkgsConfig
      stateVersion
      modules
      ;
  };

  mkDarwin = import ./mk-darwin.nix {
    inherit
      inputs
      overlays
      nixpkgsConfig
      modules
      ;
    inherit (hmBuilders) mkHomeManagerModule;
  };

  mkNixOS = import ./mk-nixos.nix {
    inherit
      inputs
      nixpkgs
      overlays
      nixpkgsConfig
      stateVersion
      mkMicroVM
      modules
      ;
    inherit (hmBuilders) mkHomeManagerModule;
  };
in
{
  inherit mkMicroVM mkNixOS mkDarwin;
  inherit (hmBuilders) mkHomeManagerLinux mkHomeManagerDarwin;

  inherit modules;
}
