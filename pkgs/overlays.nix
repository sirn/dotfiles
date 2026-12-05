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

    llm-agents = inputs.llm-agents.packages.${final.stdenv.hostPlatform.system};

    local = (import ./default.nix final prev inputs).${final.stdenv.hostPlatform.system};
  })
]
