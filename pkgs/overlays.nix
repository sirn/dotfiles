{ inputs, nixpkgsConfig }: [
  inputs.nixgl.overlay
  inputs.emacs-overlay.overlay

  (final: prev: {
    unstable = import inputs.nixpkgs-unstable {
      system = final.stdenv.hostPlatform.system;
      config = nixpkgsConfig;
    };

    nur = import inputs.nur {
      nurpkgs = final;
      pkgs = final;
    };

    llm-agents =
      let
        raw = inputs.llm-agents.packages.${final.stdenv.hostPlatform.system};
      in
      raw
      // {
        # nixpkgs-unstable made aws-lc's OpenSSL shim opt-in, so openssl-sys
        # no longer finds the `openssl.pc` this package expects.
        codex = raw.codex.overrideAttrs (prev: {
          buildInputs = prev.buildInputs ++ [ final.unstable.openssl ];
        });
      };

    local = (import ./default.nix final prev inputs).${final.stdenv.hostPlatform.system};
  })
]
