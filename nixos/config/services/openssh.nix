{ lib, ... }:

{
  services.openssh = {
    enable = true;
    ports = [ 4022 ];

    hostKeys = lib.mkDefault [
      {
        type = "ed25519";
        path = "/etc/ssh/ssh_host_ed25519_key";
      }
      {
        type = "mldsa44-ed25519";
        path = "/etc/ssh/ssh_host_mldsa44_ed25519_key";
      }
    ];
  };

  networking.firewall = {
    allowedTCPPorts = [ 4022 ];
  };
}
