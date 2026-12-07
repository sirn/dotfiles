{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkOption types;
  cfg = config.programs.zrex;

  tomlFormat = pkgs.formats.toml { };

  # zrex accepts ctrl-a..ctrl-z plus the punctuation controls it documents.
  detachKeyType = types.enum (
    [ "none" ]
    ++ map (key: "ctrl-${key}") (lib.stringToCharacters "abcdefghijklmnopqrstuvwxyz")
    ++ [
      "ctrl-\\"
      "ctrl-]"
      "ctrl-^"
      "ctrl-_"
    ]
  );
in
{
  options.programs.zrex = {
    enable = lib.mkEnableOption "zrex, a command-line client for a Rex server";

    package = mkOption {
      type = types.package;
      default = pkgs.local.zrex;
      defaultText = "pkgs.local.zrex";
      description = "The zrex package to use.";
    };

    settings = mkOption {
      type = types.submodule {
        options = {
          detachKey = mkOption {
            type = detachKeyType;
            default = "ctrl-\\";
            description = "Key that detaches from an attached block. Set it to \"none\" to forward every key to the remote block.";
          };

          pickerLayout = mkOption {
            type = types.enum [
              "compact"
              "tree"
            ];
            default = "compact";
            description = "Initial layout of the attach picker.";
          };

          servers = mkOption {
            type = types.attrsOf types.str;
            default = { };
            example = {
              office = "https://office.example.com";
              lab = "ssh://alice@lab.example.com";
            };
            description = "Saved servers, keyed by name, that `--server` accepts in place of an address. The name `local` is reserved.";
          };
        };
      };
      default = { };
      description = "Configuration written to ~/.config/zrex/config.toml.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ cfg.package ];

    xdg.configFile."zrex/config.toml".source = tomlFormat.generate "zrex-config" {
      detach_key = cfg.settings.detachKey;
      picker_layout = cfg.settings.pickerLayout;
      servers = cfg.settings.servers;
    };
  };
}
