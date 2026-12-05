{
  config,
  pkgs,
  ...
}:

{
  assertions = [
    {
      assertion = !config.services.power-profiles-daemon.enable;
      message = "services.tlp is enabled alongside services.power-profiles-daemon; choose only one.";
    }
    {
      assertion = !config.services.powerband.enable;
      message = "services.tlp is enabled alongside services.powerband; choose only one.";
    }
  ];

  services.tlp = {
    enable = true;
    package = pkgs.tlp;
    pd = {
      enable = true;
      package = pkgs.tlp-pd;
    };
    settings = {
      TLP_AUTO_SWITCH = 1;
      TLP_PROFILE_AC = "BAL";
      TLP_PROFILE_BAT = "SAV";
      TLP_PROFILE_DEFAULT = "BAL";

      # TLP maps each power profile to a platform (ACPI) profile:
      #   performance → PLATFORM_PROFILE_ON_AC
      #   balanced    → PLATFORM_PROFILE_ON_BAT
      #   power-saver → PLATFORM_PROFILE_ON_SAV
      PLATFORM_PROFILE_ON_AC = "performance";
      PLATFORM_PROFILE_ON_BAT = "balanced";
      PLATFORM_PROFILE_ON_SAV = "low-power";

      CPU_HWP_DYN_BOOST_ON_SAV = 0;
      RUNTIME_PM_ON_BAT = "auto";
      SATA_LINKPWR_ON_BAT = "min_power";
      USB_AUTOSUSPEND = 1;
      WIFI_PWR_ON_BAT = "on";
      START_CHARGE_THRESH_BAT0 = 75;
      STOP_CHARGE_THRESH_BAT0 = 80;
    };
  };
}
