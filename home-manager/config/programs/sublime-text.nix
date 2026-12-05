{
  config,
  pkgs,
  lib,
  ...
}:

let
  configHome =
    if pkgs.stdenv.hostPlatform.isLinux then
      if config.flatpak.enable then
        ".var/app/com.sublimehq.SublimeText/config/sublime-text"
      else
        ".config/sublime-text"
    else
      "Library/Application Support/Sublime Text";

  fontcfg = config.home.fonts;

  sublimeConfig = {
    theme = "Meetio Theme.sublime-theme";
    color_scheme = "auto";
    dark_color_scheme = "Meetio Darker.sublime-color-scheme";
    light_color_scheme = "Meetio Lighter.sublime-color-scheme";
    font_face = fontcfg.editor.monospace;
    font_size = fontcfg.editor.size;
    update_check = false;
  };
in
{
  home.packages =
    if pkgs.stdenv.hostPlatform.isLinux then
      if config.flatpak.enable then [ ] else with pkgs; [ sublime4 ]
    else
      [ ];

  home.file = {
    "${configHome}/Packages/Meetio Theme".source = pkgs.fetchFromGitHub {
      owner = "meetio-theme";
      repo = "sublime-meetio-theme";
      rev = "4070-7.6.1";
      sha256 = "sha256-UzyoEy1ahcJqlhUDNI47tYfsVzRo4PluPv36lDAYSVU=";
    };

    "${configHome}/Packages/Nix".source = pkgs.fetchFromGitHub {
      owner = "wmertens";
      repo = "sublime-nix";
      rev = "V2.4.0";
      sha256 = "sha256-gZFUFSiY2MxiEiiPDekiyYfQlY8+zUhXb0Y98xCpqrs=";
    };

    "${configHome}/Packages/LSP".source = pkgs.fetchFromGitHub {
      owner = "sublimelsp";
      repo = "LSP";
      rev = "4070-2.7.0";
      sha256 = "sha256-JQBzpaoqj5TxCxRpGtuac4PsOefYOO8wGA2FXoeTnQE=";
    };

    "${configHome}/Packages/Home/Preferences.sublime-settings" = {
      text = builtins.toJSON sublimeConfig;
    };
  };
}
