{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib) mkOption types mkEnableOption;
  cfg = config.services.airpipe;

  tomlFormat = pkgs.formats.toml { };

  settings = lib.recursiveUpdate cfg.settings { output.speakers = cfg.speakers; };
in
{
  options.services.airpipe = {
    enable = mkEnableOption "AirPlay 2 sender through airpipe";

    package = mkOption {
      type = types.package;
      default = pkgs.local.airpipe;
      defaultText = lib.literalExpression "pkgs.local.airpipe";
      description = "The airpipe package to run.";
    };

    speakers = mkOption {
      type = types.listOf types.str;
      default = [ ];
      description = ''
        AirPlay 2 speakers to play to. Run `airpipe list` to see speaker names.
      '';
    };

    settings = mkOption {
      type = tomlFormat.type;
      default = { };
      description = ''
        Extra airpipe settings for config.toml. The `output.speakers` value is
        controlled by services.airpipe.speakers.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = pkgs.stdenv.hostPlatform.isLinux;
        message = "services.airpipe uses PipeWire on Linux.";
      }
    ];

    home.packages = lib.mkIf pkgs.stdenv.hostPlatform.isLinux [ cfg.package ];

    xdg.configFile."airpipe/config.toml" = lib.mkIf (cfg.speakers != [ ] || cfg.settings != { }) {
      source = tomlFormat.generate "airpipe-config.toml" settings;
    };

    systemd.user.services.airpipe = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
      Unit = {
        Description = "AirPlay 2 output (airpipe)";
        After = [
          "pipewire.service"
          "pipewire-pulse.service"
          "wireplumber.service"
          "avahi-daemon.service"
        ];
        Wants = [ "pipewire.service" ];
      };
      Service = {
        ExecStart = "${lib.getExe cfg.package} run";
        Restart = "on-failure";
        RestartSec = 5;
        RestartPreventExitStatus = 3;
        Environment = [ "RUST_LOG=airpipe=info" ];
      };
      Install.WantedBy = [ "default.target" ];
    };
  };
}
