{ config, lib, ... }:

let
  cfg = config.services.airpipe;
in
{
  options.services.airpipe = {
    enable = lib.mkEnableOption "AirPlay 2 sender firewall support for airpipe";

    openFirewall = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Open UDP ports 6111 and 6112 so AirPlay 2 speakers can send timing and
        retransmission requests to airpipe.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = config.services.pipewire.enable;
        message = "services.airpipe runs airpipe against PipeWire; enable services.pipewire.";
      }
      {
        assertion = config.services.avahi.enable;
        message = "services.airpipe uses Avahi to discover AirPlay 2 speakers; enable services.avahi.";
      }
    ];

    networking.firewall = lib.mkIf cfg.openFirewall {
      allowedUDPPorts = [
        6111
        6112
      ];
    };
  };
}
