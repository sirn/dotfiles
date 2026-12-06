final: prev: inputs:
let
  inherit (prev) callPackage;

  commonPackages = {
    asdcontrol = (callPackage ./by-name/asdcontrol/package.nix { });

    ast-grep = (callPackage ./by-name/ast-grep-skills/package.nix { });

    lofi = (callPackage ./by-name/lofi/package.nix { });

    emacsPackages.phscroll = (callPackage ./by-name/phscroll/package.nix { });

    context7-cli = (callPackage ./by-name/context7-cli/package.nix { });

    exa-cli = (callPackage ./by-name/exa-cli/package.nix { });

    fizzterm = (
      callPackage ./by-name/fizzterm/package.nix { wasm-bindgen-cli = prev.wasm-bindgen-cli_0_2_121; }
    );

    impeccable = (callPackage ./by-name/impeccable/package.nix { });

    powerband = (callPackage ./by-name/powerband/package.nix { });

    pi-vcc = (callPackage ./by-name/pi-vcc/package.nix { });

    modern-web-guidance = (callPackage ./by-name/modern-web-guidance/package.nix { });

    node-textfile-collector-scripts = (
      callPackage ./by-name/node-textfile-collector-scripts/package.nix { }
    );

    repoman = (callPackage ./by-name/repoman/package.nix { });

    skill-emilkowalski = (callPackage ./by-name/skill-emilkowalski/package.nix { });

    skill-hashicorp = (callPackage ./by-name/skill-hashicorp/package.nix { });

    skill-simple-english = (callPackage ./by-name/skill-simple-english/package.nix { });

    skill-superpowers = (callPackage ./by-name/skill-superpowers/package.nix { });

    skill-tuicr = (callPackage ./by-name/skill-tuicr/package.nix { });

    tincan = (callPackage ./by-name/tincan/package.nix { });

    lsp-cli = (callPackage ./by-name/lsp-cli/package.nix { });

    wrapped-uv = (callPackage ./by-name/wrapped-uv/package.nix { });

    zrex = (callPackage ./by-name/zrex/package.nix { });
  };

  darwinPackages = commonPackages // {
    tiler = (callPackage ./by-name/tiler/package.nix { });
  };

  linuxPackages = commonPackages // rec {
    helium = (callPackage ./by-name/helium/package.nix { });

    udev-forwarder = (callPackage ./by-name/udev-forwarder/package.nix { });

    # Vendored from NixOS/nixpkgs#561724 until unattended Wayland support
    # lands upstream. Built against unstable because the packages need its
    # Flutter 3.29 toolchain.
    libdrmtap = final.unstable.callPackage ./by-name/libdrmtap/package.nix { };

    rustdesk-flutter = final.unstable.callPackage ./by-name/rustdesk-flutter/package.nix { };

    rustdesk-flutter-unattended-wayland =
      final.unstable.callPackage ./by-name/rustdesk-flutter-unattended-wayland/package.nix
        { inherit libdrmtap rustdesk-flutter; };
  };
in
{
  x86_64-linux = linuxPackages;
  aarch64-linux = linuxPackages;
  x86_64-darwin = darwinPackages;
  aarch64-darwin = darwinPackages;
}
