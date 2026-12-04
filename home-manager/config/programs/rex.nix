{ pkgs, ... }:

{
  programs.rex.enable = true;

  services.rex.enable = !pkgs.stdenv.hostPlatform.isDarwin;
}
