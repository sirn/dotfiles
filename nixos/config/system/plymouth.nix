{
  boot.plymouth = {
    enable = true;
  };

  boot.consoleLogLevel = 3;

  boot.kernelParams = [
    "quiet"
    "udev.log_level=3"
  ];
}
