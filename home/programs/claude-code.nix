{
  config,
  pkgs,
  lib,
  ...
}:

let
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

  # MCP servers we want available user-wide. They live inside ~/.claude.json,
  # a blob Claude Code also uses for local app state (history, caches, IDs),
  # so we can't manage the whole file declaratively — instead we merge these
  # in on activation and only fill in servers that aren't already present.
  # Secrets: left as placeholders on purpose, fill in manually after rebuild.
  mcpServers = {
    kubernetes-mcp-server = {
      command = "npx";
      args = [
        "-y"
        "kubernetes-mcp-server@latest"
        "--read-only"
      ];
      env.KUBECONFIG = "${config.home.homeDirectory}/src/kubeconfigs/staging-k8s-cluster-kubeconfig.yaml";
    };
    # Read-only by design: gcloud-mcp refuses mutating gcloud commands and
    # uses whatever the local gcloud CLI is authenticated for.
    gcloud = {
      command = "npx";
      args = [
        "-y"
        "@google-cloud/gcloud-mcp"
      ];
    };
    gitlab = {
      type = "http";
      url = "https://gitlab.com/api/v4/mcp";
    };
    github = {
      command = pkgs.writeShellScript "github-mcp" ''
        GITHUB_PERSONAL_ACCESS_TOKEN="$(${lib.getExe pkgs.gh} auth token)" || exit
        export GITHUB_PERSONAL_ACCESS_TOKEN
        exec ${lib.getExe pkgs.github-mcp-server} stdio
      '';
      args = [ ];
    };
    grafana = {
      type = "stdio";
      command = "mcp-grafana";
      args = [ ];
      env = {
        GRAFANA_URL = "https://civalgo.grafana.net";
        GRAFANA_SERVICE_ACCOUNT_TOKEN = "REPLACE_ME";
      };
    };
  };

  # settings.json is also written to at runtime by Claude Code itself (autoMode
  # learned context, plugin toggles, ...), so we can't own it as a symlink -
  # doing so means every runtime write flips it back into a plain file and the
  # next switch would either clobber that state or need a backup dance. Merge
  # our managed keys in instead, same approach as mcpServers below.
  managedSettings = builtins.fromJSON (builtins.readFile ./claude/settings.json);
in
{
  home = {
    activation.claudeCodeSettings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      path="$HOME/.claude/settings.json"
      [ -f "$path" ] || echo '{}' > "$path"
      desired=${lib.escapeShellArg (builtins.toJSON managedSettings)}
      tmp="$(mktemp)"
      ${pkgs.jq}/bin/jq --argjson desired "$desired" '. * $desired' "$path" > "$tmp"
      mv "$tmp" "$path"
    '';

    activation.claudeCodeMcpServers = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      claudeJson="$HOME/.claude.json"
      [ -f "$claudeJson" ] || echo '{}' > "$claudeJson"
      desired=${lib.escapeShellArg (builtins.toJSON mcpServers)}
      tmp="$(mktemp)"
      ${pkgs.jq}/bin/jq \
        --argjson desired "$desired" \
        '.mcpServers = ((.mcpServers // {}) as $cur
          | ($desired | to_entries | map(select(.key as $k | ($cur | has($k)) | not)) | from_entries) as $missing
          | $cur + $missing)' \
        "$claudeJson" > "$tmp"
      mv "$tmp" "$claudeJson"
    '';

    file = {
      ".config/herdr/config.toml" = lib.mkIf isDarwin {
        source = ./claude/herdr-config.toml;
      };

      ".claude/skills/agent-browser".source = "${pkgs.agent-browser}/skills/agent-browser";

      ".claude/statusline.sh" = {
        source = ./claude/statusline.sh;
        executable = true;
      };
    };
  };
}
