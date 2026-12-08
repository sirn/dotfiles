{ config, lib, ... }:

{
  programs._1password-gui = {
    enable = true;
    polkitPolicyOwners = lib.attrNames (
      lib.filterAttrs (_: user: user.isNormalUser) config.users.users
    );
  };

  programs._1password.enable = true;
}
