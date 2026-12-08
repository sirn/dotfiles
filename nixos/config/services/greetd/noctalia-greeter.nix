{ config, lib, ... }:

{
  imports = [ ./base.nix ];

  services.displayManager.noctalia-greeter = {
    enable = true;
    passwordlessSyncUsers = lib.attrNames (
      lib.filterAttrs (_: user: user.isNormalUser) config.users.users
    );
  };

  home-manager.sharedModules = [
    { programs.noctalia.settings.shell.greeter_sync.auto_sync = true; }
  ];
}
