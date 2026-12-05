{
  config,
  lib,
  pkgs,
  ...
}:

{
  programs.thunderbird = {
    enable = true;
    package = if pkgs.stdenv.hostPlatform.isLinux then pkgs.thunderbird else null;

    profiles = {
      main = {
        isDefault = true;
      };
    };
  };
}
