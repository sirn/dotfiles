{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.pi-coding-agent;
in
{
  options.programs.pi-coding-agent.extensionCustom = lib.mkOption {
    type = lib.types.attrsOf (pkgs.formats.json { }).type;
    default = { };
    description = "Configuration written to each Pi extension's custom directory.";
  };

  config = lib.mkIf cfg.enable {
    home.file = lib.mapAttrs' (
      name: value:
      lib.nameValuePair "${cfg.configDir}/custom/${name}/config.json" { text = builtins.toJSON value; }
    ) cfg.extensionCustom;
  };
}
