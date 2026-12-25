{
  config,
  lib,
  pkgs,
  sops-nix,
  ...
}:
{
  imports = [ sops-nix.homeManagerModules.sops ];

  sops = {
    defaultSopsFile = ../secrets/personal.sops.yaml;
    age.keyFile = "${config.home.homeDirectory}/.config/sops/age/keys.txt";

    secrets = {
      "homeassistant/url" = { };
      "homeassistant/token" = { };
    };

    templates = {
      # Rendered directly to ~/.pi/agent/mcp.json (replaces home.file.".pi/agent/mcp.json")
      "pi-mcp.json" = {
        path = "${config.home.homeDirectory}/.pi/agent/mcp.json";
        content = builtins.toJSON {
          mcpServers = config.programs.antigravity-cli.mcpServers // {
            homeassistant = {
              url = config.sops.placeholder."homeassistant/url";
              headers.Authorization = "Bearer ${config.sops.placeholder."homeassistant/token"}";
              enabled = true;
            };
          };
        };
      };

      # Snippet merged into Antigravity CLI's mutable ~/.gemini/config/mcp_config.json
      "antigravity-ha-mcp.json" = {
        content = builtins.toJSON {
          mcpServers.homeassistant = {
            serverUrl = config.sops.placeholder."homeassistant/url";
            headers.Authorization = "Bearer ${config.sops.placeholder."homeassistant/token"}";
            disabled = false;
          };
        };
      };
    };
  };

  # Personal hosts render ~/.pi/agent/mcp.json via sops.templates instead of a Nix store file.
  home.file.".pi/agent/mcp.json".enable = false;

  home.activation = {
    # Upstream sops-nix runs launchctl bootout/bootstrap unordered (before setupLaunchAgents
    # installs the plist) and without --wait, which can trigger I/O error 5 on macOS.
    sops-nix = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin (
      lib.mkForce (
        lib.hm.dag.entryAfter [ "setupLaunchAgents" ] ''
          run /bin/launchctl kickstart -k "gui/$(/usr/bin/id -u)/org.nix-community.home.sops-nix"
        ''
      )
    );

    mergeHomeassistantMcp = lib.hm.dag.entryAfter [ "antigravitySettings" "sops-nix" ] ''
      ha_mcp=${lib.escapeShellArg config.sops.templates."antigravity-ha-mcp.json".path}
      target=${lib.escapeShellArg "${config.home.homeDirectory}/.gemini/config/mcp_config.json"}
      if [[ ! -v DRY_RUN ]]; then
        ${lib.optionalString pkgs.stdenv.hostPlatform.isDarwin ''
          # launchctl kickstart is async; wait briefly for sops-install-secrets to finish.
          for _ in $(seq 1 50); do
            state=$(/bin/launchctl print "gui/$(/usr/bin/id -u)/org.nix-community.home.sops-nix" 2>/dev/null | sed -n 's/^[[:space:]]*state = //p')
            if [[ "$state" == "not running" && -s "$ha_mcp" ]]; then
              break
            fi
            sleep 0.1
          done
        ''}
        if [[ -s "$ha_mcp" ]]; then
          mkdir -p "$(dirname "$target")"
          tmp="$(mktemp "$target.tmp.XXXXXX")"
          chmod 600 "$tmp"
          if [[ -s "$target" ]]; then
            ${lib.getExe pkgs.jq} -s '.[0] * .[1]' "$target" "$ha_mcp" > "$tmp"
          else
            cp "$ha_mcp" "$tmp"
          fi
          mv -f "$tmp" "$target"
        else
          warnEcho "sops template $ha_mcp not ready; skipping Home Assistant MCP merge"
        fi
      fi
    '';
  };
}
