{ lib, pkgs, ... }:

{
  programs.opencode = {
    enable = true;
    extraPackages = [ pkgs.wakatime-cli ];

    settings = {
      model = "openai/gpt-6-sol";
      small_model = "openai/gpt-6-luna";
      share = "disabled";

      provider.lmstudio = {
        npm = "@ai-sdk/openai-compatible";
        name = "LM Studio (local)";
        options.baseURL = "http://192.168.2.89:1234/v1";
        models."qwen/qwen4-35b-a3b" = {
          name = "Qwen4 35B A3B";
          tool_call = true;
        };
        models."qwen/qwen3.8-27b" = {
          name = "Qwen3.8 27B";
          tool_call = true;
        };
      };

      providers.unsloth = {
        name = "Unsloth Studio (desktop)";
        package = "@opencode/ai/providers/openai-compatible";
        settings = {
          baseURL = "http://192.168.28.11:8888/v1";
          apiKey = "{file:~/.local/share/opencode/unsloth-api-key}";
        };
        models."qwen4-35b-a3b" = {
          modelID = "unsloth/Qwen4-35B-A3B-GGUF";
          name = "Qwen4 35B A3B (Unsloth)";
          capabilities = {
            tools = true;
            input = [ "text" ];
            output = [ "text" ];
          };
          limit = {
            context = 73472;
            output = 8192;
          };
        };
      };

      plugin = [
        "@dietrichgebert/ponytail@4.10.0"
        "@mohak34/opencode-notifier@0.3.0"
        "opencode-wakatime@1.3.9"
      ];

      mcp = {
        # Read-only by design: gcloud-mcp refuses mutating gcloud commands and
        # uses whatever the local gcloud CLI is authenticated for.
        gcloud = {
          type = "local";
          command = [
            "npx"
            "-y"
            "@google-cloud/gcloud-mcp"
          ];
        };

        gitlab = {
          type = "remote";
          url = "https://gitlab.com/api/v4/mcp";
        };

        github = {
          type = "local";
          command = [
            (pkgs.writeShellScript "github-mcp" ''
              GITHUB_PERSONAL_ACCESS_TOKEN="$(${lib.getExe pkgs.gh} auth token)" || exit
              export GITHUB_PERSONAL_ACCESS_TOKEN
              exec ${lib.getExe pkgs.github-mcp-server} stdio
            '')
          ];
        };

        playwright = {
          type = "local";
          command = [
            "${pkgs.nodejs_22}/bin/npx"
            "-y"
            "@playwright/mcp@latest"
          ]
          ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            "--executable-path"
            (lib.getExe pkgs.chromium)
          ];
          enabled = true;
          timeout = 30000;
        };
      };

      agent = {
        plan = {
          model = "openai/gpt-6-astra";
          variant = "medium";
        };
        build = {
          model = "openai/gpt-6-sol";
          variant = "medium";
        };
        general = {
          model = "openai/gpt-6-sol";
          variant = "medium";
        };
        explore = {
          model = "openai/gpt-6-luna";
          variant = "medium";
        };
        title = {
          model = "openai/gpt-6-luna";
          variant = "low";
        };
        summary = {
          model = "openai/gpt-6-luna";
          variant = "low";
        };
        compaction = {
          model = "openai/gpt-6-sol";
          variant = "medium";
        };
      };

      compaction = {
        auto = true;
        prune = true;
        tail_turns = 8;
      };
      tool_output = {
        max_lines = 1000;
        max_bytes = 51200;
      };
    };

    tui.theme = "flexoki";
  };

  xdg.configFile."opencode/opencode-notifier.json".text = builtins.toJSON {
    sound = false;
    notification = true;
    suppressWhenFocused = true;
    minDuration = 10;
  };

  xdg.configFile."opencode/skills/agent-browser".source =
    "${pkgs.agent-browser}/skills/agent-browser";

  home.activation.backupUnmanagedOpenCodeConfig = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
    path="$HOME/.config/opencode/opencode.json"
    if [ -e "$path" ] && [ ! -L "$path" ]; then
      if [ -e "$path.pre-nix" ]; then
        echo "Refusing to overwrite $path.pre-nix" >&2
        exit 1
      fi
      mv "$path" "$path.pre-nix"
    fi
  '';
}
