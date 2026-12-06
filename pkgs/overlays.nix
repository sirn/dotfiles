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

    # test-quant-type-selection reads model metadata from Hugging Face, so a
    # stale upstream snapshot fails the build wherever the sandbox is off.
    llama-cpp = prev.llama-cpp.overrideAttrs (old: {
      disabledTests = (old.disabledTests or [ ]) ++ [ "test-quant-type-selection" ];
    });

    local = (import ./default.nix final prev inputs).${final.stdenv.hostPlatform.system};
  })
]
