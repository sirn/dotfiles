{
  imports = [
    # system
    ./system/defaults.nix
    ./system/linux-builder.nix
    ./system/nix.nix
    ./system/pam.nix

    # programs
    ./programs/age.nix
    ./programs/sops.nix
    ./programs/zsh.nix
  ];
}
