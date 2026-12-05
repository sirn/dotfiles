{
  config,
  pkgs,
  lib,
  ...
}:

let
  plasmacfg = config.services.desktopManager.plasma6;

  greetdPam = config.security.pam.services.greetd;
  kwalletRule = {
    control = "optional";
    modulePath = "${greetdPam.kwallet.package}/lib/security/pam_kwallet5.so";
  };
in
{
  environment.systemPackages = with pkgs; [ kdePackages.kwallet ];

  security.pam.services = with pkgs; {
    "login" = {
      kwallet = lib.mkIf plasmacfg.enable {
        enable = true;
        forceRun = true;
        package = kdePackages.kwallet-pam;
      };
    };
    "greetd" = lib.mkIf config.services.greetd.enable {
      kwallet = {
        enable = true;
        forceRun = true;
        package = kdePackages.kwallet-pam;
      };

      # greetd delegates to login instead of generating its own KWallet hooks.
      rules =
        lib.mkIf
          (
            greetdPam.kwallet.enable
            && !greetdPam.useDefaultRules
            && !config.security.pam.services.login.kwallet.enable
          )
          {
            auth.kwallet = kwalletRule // {
              order = greetdPam.rules.auth.login.order + 10;
            };
            session.kwallet = kwalletRule // {
              order = greetdPam.rules.session.login.order + 10;
              settings.force_run = greetdPam.kwallet.forceRun;
            };
          };
    };
  };
}
