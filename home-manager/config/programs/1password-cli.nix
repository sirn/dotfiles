{ pkgs, ... }:

{
  assertions = [
    {
      assertion = pkgs.stdenv.hostPlatform.isDarwin;
      message = "1Password CLI must be installed with the NixOS module programs._1password on Linux.";
    }
  ];

  home.packages = [ pkgs._1password-cli ];
}
