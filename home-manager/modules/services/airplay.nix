{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.airplay;

  settingsFormat = pkgs.formats.libconfig { };

  defaults = {
    general = {
      name = cfg.name;
      output_backend = cfg.outputBackend;
      service_type = cfg.serviceType;
    }
    // lib.optionalAttrs (cfg.port != null) { port = cfg.port; };

    pipewire = lib.optionalAttrs (cfg.sinkTarget != null) { sink_target = cfg.sinkTarget; };
  };

  configFile = settingsFormat.generate "shairport-sync.conf" (
    lib.recursiveUpdate defaults cfg.settings
  );
in
{
  options.services.airplay = {
    enable = lib.mkEnableOption "AirPlay 2 receiver";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.shairport-sync-airplay2;
      defaultText = lib.literalExpression "pkgs.shairport-sync-airplay2";
      description = "The shairport-sync package to run the receiver.";
    };

    name = lib.mkOption {
      type = lib.types.str;
      default = "%H";
      description = ''
        Name that the receiver advertises to AirPlay senders. "%H" expands to
        the host name.
      '';
    };

    port = lib.mkOption {
      type = lib.types.nullOr lib.types.port;
      default = null;
      description = ''
        Service port to listen on. Leave null to use the shairport-sync default
        for the service type (7000 for AirPlay 2 and 5000 for classic AirPlay).
      '';
    };

    serviceType = lib.mkOption {
      type = lib.types.enum [
        "auto"
        "airplay2"
        "classic"
      ];
      default = "airplay2";
      description = "AirPlay service type to offer to senders.";
    };

    outputBackend = lib.mkOption {
      type = lib.types.str;
      default = "pipewire";
      description = "shairport-sync output backend.";
    };

    sinkTarget = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "PipeWire node name to play into. Leave null to follow the default sink.";
    };

    settings = lib.mkOption {
      type = settingsFormat.type;
      default = { };
      description = "Extra shairport-sync settings that override the module defaults.";
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = pkgs.stdenv.hostPlatform.isLinux;
        message = "services.airplay runs shairport-sync as a systemd user service, which is Linux only.";
      }
    ];

    home.packages = lib.mkIf pkgs.stdenv.hostPlatform.isLinux [ cfg.package ];

    # PipeWire runs in the user session, so shairport-sync runs as a user
    # service that connects to the session PipeWire instance.
    systemd.user.services.shairport-sync = lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
      Unit = {
        Description = "Shairport Sync AirPlay 2 receiver";
        After = [ "pipewire.service" ];
        Wants = [ "pipewire.service" ];
      };
      Install.WantedBy = [ "default.target" ];
      Service = {
        ExecStart = "${lib.getExe cfg.package} -c ${configFile}";
        Slice = lib.mkDefault "app.slice";
        Restart = "on-failure";
      };
    };
  };
}
