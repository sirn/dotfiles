{
  lib,
  pkgs,
  config,
  ...
}:

let
  cfg = config.programs.lofi;
  tomlFormat = pkgs.formats.toml { };

  permissionType = lib.types.submodule {
    options = {
      path = lib.mkOption {
        type = lib.types.str;
        example = "~/notes";
        description = "Directory tree granted to the file tools outside the workspace root. ~ expands to the home directory.";
      };
      access = lib.mkOption {
        type = lib.types.enum [
          "read"
          "write"
        ];
        default = "read";
        description = "Access level the grant allows. Defaults to read so an omitted field never widens to write.";
      };
    };
  };

  decisionType = lib.types.submodule {
    options = {
      known = lib.mkOption {
        type = lib.types.nullOr lib.types.number;
        default = null;
        example = 0.3;
        description = "Minimum probability that the decision model recognizes the command utilities.";
      };
      destructive = lib.mkOption {
        type = lib.types.nullOr lib.types.number;
        default = null;
        example = 0.5;
        description = "Maximum destructiveness score allowed by the decision gate.";
      };
      exposure = lib.mkOption {
        type = lib.types.nullOr lib.types.number;
        default = null;
        example = 0.5;
        description = "Maximum secret-exposure or remote-code risk allowed by the decision gate.";
      };
      authorized = lib.mkOption {
        type = lib.types.nullOr lib.types.number;
        default = null;
        example = 0.75;
        description = "Minimum user-authorization probability required when scope requires authorization.";
      };
      wide_scope_mass = lib.mkOption {
        type = lib.types.nullOr lib.types.number;
        default = null;
        example = 0.4;
        description = "Maximum wide-scope probability mass allowed without explicit user authorization.";
      };
    };
  };

  steerType = lib.types.submodule {
    options = {
      match = lib.mkOption {
        type = lib.types.str;
        example = "git";
        description = "Pattern to match against the command.";
      };
      mode = lib.mkOption {
        type = lib.types.enum [
          "exact"
          "prefix"
          "substring"
          "args"
        ];
        default = "prefix";
        description = "Match mode: exact, prefix, substring, or args. Defaults to prefix, like plain-string command rules.";
      };
      hint = lib.mkOption {
        type = lib.types.str;
        example = "Use jj instead: jj status, jj diff -s, jj commit.";
        description = "Body of the refusal message the bash tool shows in place of the command.";
      };
    };
  };

  autoModeType = lib.types.nullOr (
    lib.types.submodule {
      options = {
        enable = lib.mkOption {
          type = lib.types.bool;
          description = "Whether to enable LLM-based auto mode pre-approval.";
        };
        provider = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "openai";
          description = "LLM provider used for auto mode approval. Omit it when model is a qualified model query.";
        };
        model = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "gpt-5.6-luna";
          description = "Chat model used for auto mode approval. Accepts a model id or a provider/model query. Required unless decision_model is set.";
        };
        decision_model = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          example = "cloudflare/clef-flash";
          description = "Decision model that gates commands with typed questions before the chat evaluator runs. Accepts a model id or a model query. Required unless model is set.";
        };
        max_tokens = lib.mkOption {
          type = lib.types.nullOr lib.types.int;
          default = null;
          example = 256;
          description = "Maximum number of tokens for an auto mode response. Defaults to the selected model's output limit.";
        };
        timeout_ms = lib.mkOption {
          type = lib.types.int;
          default = 30000;
          example = 30000;
          description = "Maximum duration of one auto mode evaluation in milliseconds. Defaults to 30000 for either evaluation stage.";
        };
        approval_timeout_ms = lib.mkOption {
          type = lib.types.nullOr lib.types.int;
          default = null;
          example = 120000;
          description = "Milliseconds before an unanswered escalated prompt or custom [[ask]] prompt auto-denies (0 disables). Defaults to 120000.";
        };
        decision = lib.mkOption {
          type = lib.types.nullOr decisionType;
          default = null;
          description = "Decision-model gate thresholds, written under [auto_mode.decision]. Unset fields keep the calibrated defaults.";
        };
      };
    }
  );

  dropNulls = lib.filterAttrs (_: value: value != null);

  autoModelExcludes = lib.filterAttrs (_: autoModel: autoModel.exclude != [ ]) cfg.autoModels;

  # autoModels.exclude shares [providers.<name>.auto_models] with settings, so
  # merge the typed entries into the settings tree instead of overwriting it.
  configToml = lib.recursiveUpdate cfg.settings (
    lib.optionalAttrs (autoModelExcludes != { }) {
      providers = lib.mapAttrs (_: autoModel: {
        auto_models.exclude = autoModel.exclude;
      }) autoModelExcludes;
    }
  );
in
{
  options.programs.lofi = {
    enable = lib.mkEnableOption "The Lofi coding agent";

    package = lib.mkOption {
      type = lib.types.package;
      default = pkgs.local.lofi;
      description = "The Lofi coding agent package to use.";
    };

    settings = lib.mkOption {
      type = tomlFormat.type;
      default = { };
      description = "Settings written to ~/.config/lofi/config.toml.";
    };

    autoModels = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule {
          options.exclude = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            example = [
              "^text-embedding-"
              "^tts-"
            ];
            description = "Regular expressions matched against remote model ids from [providers.<name>.auto_models] exclude. Anchor with ^ and $ to exclude a single id. Static models are never filtered. Lofi validates the patterns when it loads the configuration.";
          };
        }
      );
      default = { };
      example = {
        cloudflare = {
          exclude = [
            "^text-embedding-"
            "^tts-"
          ];
        };
      };
      description = "Remote model discovery exclusions per provider, written under [providers.<name>.auto_models] exclude in config.toml. Merged over the same key in settings, so a provider block can hold both discovered settings and exclusions.";
    };

    permissions = lib.mkOption {
      type = lib.types.listOf permissionType;
      default = [ ];
      example = [
        {
          path = "/nix/store";
          access = "read";
        }
        {
          path = "~/notes";
          access = "write";
        }
      ];
      description = "Directories granted to the file tools outside the workspace root, written to [[permissions]] in config.toml.";
    };

    policy = lib.mkOption {
      type = lib.types.submodule {
        options = {
          rules = lib.mkOption {
            type = tomlFormat.type;
            default = { };
            description = "Shell policy rules (allow/ask/deny, wrappers, redirects, heredocs) written to policy.toml.";
          };
          steer = lib.mkOption {
            type = lib.types.listOf steerType;
            default = [ ];
            example = [
              {
                match = "git";
                hint = "Use jj instead: jj status, jj diff -s, jj commit.";
              }
            ];
            description = "Commands the bash tool refuses with a hint about the tool to use instead, written to [[steer]] in policy.toml.";
          };
          auto_mode = lib.mkOption {
            type = autoModeType;
            default = null;
            description = "Auto mode configuration (enable/provider/model/decision_model/max_tokens/timeout_ms/approval_timeout_ms/decision).";
          };
        };
      };
      default = { };
      description = "Shell policy written to ~/.config/lofi/policy.toml.";
    };

    instructionText = lib.mkOption {
      type = lib.types.lines;
      default = "";
      description = "The instruction text to use as the agent's AGENTS.md baseline.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ cfg.package ];

    home.file = {
      ".config/lofi/AGENTS.md".text = cfg.instructionText;
      ".config/lofi/policy.toml".source = tomlFormat.generate "lofi-policy" (
        cfg.policy.rules
        // lib.optionalAttrs (cfg.policy.steer != [ ]) { steer = cfg.policy.steer; }
        // lib.optionalAttrs (cfg.policy.auto_mode != null) {
          auto_mode =
            dropNulls cfg.policy.auto_mode
            // lib.optionalAttrs (cfg.policy.auto_mode.decision != null) {
              decision = dropNulls cfg.policy.auto_mode.decision;
            };
        }
      );
    }
    // lib.optionalAttrs (configToml != { } || cfg.permissions != [ ]) {
      ".config/lofi/config.toml".source = tomlFormat.generate "lofi-config" (
        configToml // lib.optionalAttrs (cfg.permissions != [ ]) { permissions = cfg.permissions; }
      );
    };
  };
}
