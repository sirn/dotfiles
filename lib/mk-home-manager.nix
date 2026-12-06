{
  inputs,
  nixpkgs,
  overlays,
  nixpkgsConfig,
  stateVersion,
  modules,
}:
let
  hmConfig = modules.homeManager.config;

  homeManagerModules = [
    # Home Manager modules
    inputs.direnv-op.homeModules.default
    inputs.niri.homeModules.niri
    inputs.nix-index-database.homeModules.nix-index
    inputs.noctalia.homeModules.default
    inputs.rex.homeManagerModules.default
    inputs.sops-nix.homeManagerModules.sops

    # Configurations
    ../home-manager/modules
  ];

  mkHomeManagerBaseModule = { username, homeDirectory }: {
    nixpkgs.overlays = overlays;
    nixpkgs.config = nixpkgsConfig;
    programs.home-manager.enable = true;
    home.username = username;
    home.homeDirectory = homeDirectory;
    home.stateVersion = stateVersion;
    news.display = "silent";
  };

  # Home Manager as a NixOS or nix-darwin module, for both system builders.
  mkHomeManagerModule =
    {
      username,
      homeDirectory,
      extraHomeModules,
    }:
    { lib, pkgs, ... }:
    let
      hm-backup = pkgs.writeScriptBin "hm-backup" ''
        #!${pkgs.runtimeShell}
        mv "$1" "$1.backup.$(date +%s)"
      '';
    in
    {
      home-manager.useGlobalPkgs = false;
      home-manager.useUserPackages = true;
      home-manager.backupCommand = lib.getExe hm-backup;
      home-manager.extraSpecialArgs = { inherit hmConfig; };
      home-manager.users.${username}.imports = [
        (mkHomeManagerBaseModule { inherit username homeDirectory; })
      ]
      ++ homeManagerModules
      ++ extraHomeModules;
    };

  mkHomeManager =
    {
      username,
      system,
      homeDirectory,
      extraModules ? [ ],
    }:
    inputs.home-manager.lib.homeManagerConfiguration {
      pkgs = nixpkgs.legacyPackages.${system};
      extraSpecialArgs = { inherit hmConfig; };
      modules = [
        (mkHomeManagerBaseModule { inherit username homeDirectory; })
      ]
      ++ homeManagerModules
      ++ extraModules;
    };
in
{
  inherit homeManagerModules mkHomeManagerModule;

  mkHomeManagerLinux =
    {
      username ? "sirn",
      system ? "x86_64-linux",
      homeDirectory ? "/home/${username}",
      extraModules ? [ ],
    }:
    mkHomeManager {
      inherit
        username
        system
        homeDirectory
        extraModules
        ;
    };

  mkHomeManagerDarwin =
    {
      username ? "sirn",
      system ? "aarch64-darwin",
      homeDirectory ? "/Users/${username}",
      extraModules ? [ ],
    }:
    mkHomeManager {
      inherit
        username
        system
        homeDirectory
        extraModules
        ;
    };
}
