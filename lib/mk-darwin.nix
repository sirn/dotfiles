{
  inputs,
  overlays,
  nixpkgsConfig,
  mkHomeManagerModule,
  modules,
}:
{
  username ? "sirn",
  system ? "aarch64-darwin",
  homeDirectory ? "/Users/${username}",
  extraModules ? [ ],
  extraHomeModules ? [ ],
}:
let
  darwinConfig = modules.darwin.config;
in
inputs.nix-darwin.lib.darwinSystem {
  inherit system;

  specialArgs = { inherit darwinConfig; };

  modules = [
    {
      nixpkgs.overlays = overlays;
      nixpkgs.config = nixpkgsConfig;
      # nix-darwin uses its own integer state version, not the nixpkgs release.
      system.stateVersion = 6;
      system.primaryUser = username;
      users.users.${username}.home = homeDirectory;
    }

    # nix-darwin modules
    inputs.sops-nix.darwinModules.sops

    # Home Manager
    inputs.home-manager.darwinModules.home-manager
    (mkHomeManagerModule { inherit username homeDirectory extraHomeModules; })
  ]
  ++ extraModules;
}
