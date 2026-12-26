{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.airplay;
in
{
  options.services.airplay = {
    enable = lib.mkEnableOption "AirPlay 2 receiver system support";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.nqptp;
      defaultText = lib.literalExpression "pkgs.nqptp";
      description = "The nqptp package that provides PTP timing to the receiver.";
    };

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Open the ports that an AirPlay 2 receiver needs: TCP 5000 and 7000,
        UDP 319 and 320 for PTP timing, and the 32768 to 60999 ephemeral port
        range for audio and control traffic.
      '';
    };

    sender = {
      enable = lib.mkEnableOption "AirPlay sender support through PipeWire";

      openFirewall = lib.mkOption {
        type = lib.types.bool;
        default = true;
        description = ''
          Open UDP ports 6001 and 6002, which RAOP uses for timing and control
          data.
        '';
      };
    };
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.enable {
      assertions = [
        {
          assertion = config.services.avahi.enable;
          message = "services.airplay needs Avahi to advertise the receiver over mDNS; enable services.avahi.";
        }
      ];

      environment.systemPackages = [ cfg.package ];

      # nqptp binds the PTP ports 319 and 320, which systemd grants through
      # CAP_NET_BIND_SERVICE. Its /dev/shm files are mode 0666 so the user
      # service that runs shairport-sync can read the clock.
      systemd.services.nqptp = {
        description = "Not Quite PTP timing daemon for AirPlay 2 receivers";
        wantedBy = [ "multi-user.target" ];
        after = [ "network.target" ];
        serviceConfig = {
          ExecStart = lib.getExe cfg.package;
          DynamicUser = true;
          AmbientCapabilities = [ "CAP_NET_BIND_SERVICE" ];
          CapabilityBoundingSet = [ "CAP_NET_BIND_SERVICE" ];
          LimitRTPRIO = 6;
          Restart = "on-failure";
        };
      };

      # shairport-sync runs as a user service and publishes the receiver
      # through Avahi, so allow user service publishing.
      services.avahi.settings.publish.disable-user-service-publishing = false;

      networking.firewall = lib.mkIf cfg.openFirewall {
        allowedTCPPorts = [
          5000
          7000
        ];
        allowedUDPPorts = [
          319
          320
        ];
        allowedTCPPortRanges = [
          {
            from = 32768;
            to = 60999;
          }
        ];
        allowedUDPPortRanges = [
          {
            from = 32768;
            to = 60999;
          }
        ];
      };
    })

    (lib.mkIf cfg.sender.enable {
      assertions = [
        {
          assertion = config.services.pipewire.enable;
          message = "services.airplay.sender uses the PipeWire RAOP discovery module; enable services.pipewire.";
        }
        {
          assertion = config.services.avahi.enable;
          message = "services.airplay.sender uses Avahi to discover AirPlay devices; enable services.avahi.";
        }
      ];

      services.pipewire.extraConfig.pipewire."10-raop-discover" = {
        "context.modules" = [
          {
            name = "libpipewire-module-raop-discover";
            args = { };
          }
        ];
      };

      services.pipewire.raopOpenFirewall = cfg.sender.openFirewall;
    })
  ];
}
