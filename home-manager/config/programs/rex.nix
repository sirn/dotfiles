{ lib, pkgs, ... }:

{
  programs.rex.enable = true;
  services.rex = lib.mkIf pkgs.stdenv.hostPlatform.isLinux { enable = true; };
}
