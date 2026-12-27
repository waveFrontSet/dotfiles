{
  config,
  lib,
  pkgs,
  mattpocock-skills,
  ponytail,
  ...
}:
let
  pyright = pkgs.writeShellApplication {
    name = "pyright";
    runtimeInputs = [ pkgs.basedpyright ];
    text = ''
      exec basedpyright "$@"
    '';
  };

  agyPyRecord = pkgs.writeShellApplication {
    name = "agy-py-record";
    runtimeInputs = [ pkgs.jq ];
    text = ''
      input=$(cat)
      err=$(jq -r '.error // empty' <<< "$input")
      file_path=$(jq -r '.toolCall.args.Path // empty' <<< "$input")
      conv_id=$(jq -r '.conversationId // empty' <<< "$input")

      if [[ -z "$err" && -n "$file_path" && -n "$conv_id" && -f "$file_path" ]]; then
        case "$file_path" in
          *.py | *.pyi)
            printf '%s\n' "$file_path" >> "/tmp/agy-py-dirty-''${conv_id}"
            ;;
        esac
      fi
      printf '{}\n'
    '';
  };

  agyPyCheck = pkgs.writeShellApplication {
    name = "agy-py-check";
    runtimeInputs = [ pkgs.jq ];
    text = ''
      input=$(cat)
      conv_id=$(jq -r '.conversationId // empty' <<< "$input")
      cwd=$(jq -r '.cwd // .workspacePaths[0] // empty' <<< "$input")
      dirty="/tmp/agy-py-dirty-''${conv_id}"

      if [[ -z "$conv_id" || ! -s "$dirty" ]]; then
        printf '{}\n'
        exit 0
      fi

      files=()
      while IFS= read -r f; do
        [[ -f "$f" ]] && files+=("$f")
      done < <(sort -u "$dirty")
      rm -f "$dirty"

      if [[ ''${#files[@]} -eq 0 ]]; then
        printf '{}\n'
        exit 0
      fi

      find_project_root() {
        local dir venv_dir=""
        dir=$(dirname "$1")
        while [[ "$dir" != "/" && "$dir" != "." ]]; do
          if [[ -f "$dir/pyproject.toml" ]]; then
            printf '%s\n' "$dir"
            return 0
          fi
          if [[ -z "$venv_dir" && -d "$dir/.venv" ]]; then
            venv_dir="$dir"
          fi
          dir=$(dirname "$dir")
        done
        printf '%s\n' "$venv_dir"
      }

      find_tool() {
        local dir="$1" tool="$2"
        while [[ -n "$dir" && "$dir" != "/" && "$dir" != "." ]]; do
          if [[ -x "$dir/.venv/bin/$tool" ]]; then
            printf '%s\n' "$dir/.venv/bin/$tool"
            return 0
          fi
          dir=$(dirname "$dir")
        done
        command -v "$tool" 2>/dev/null || return 1
      }

      run_tool() {
        local dir="$1" tool="$2" bin
        shift 2
        if bin=$(find_tool "$dir" "$tool"); then
          (cd "$dir" && "$bin" "$@")
        else
          return 0
        fi
      }

      declare -A project_files=()
      standalone_files=()

      for f in "''${files[@]}"; do
        root=$(find_project_root "$f")
        if [[ -n "$root" ]]; then
          project_files["$root"]+="$f"$'\n'
        else
          standalone_files+=("$f")
        fi
      done

      errors=""

      for root in "''${!project_files[@]}"; do
        group_files=()
        while IFS= read -r f; do
          [[ -n "$f" ]] && group_files+=("$f")
        done <<< "''${project_files[$root]}"

        if ! out=$(run_tool "$root" ruff check --no-fix "''${group_files[@]}" 2>&1); then
          errors+="[$root] ruff check:"$'\n'"$out"$'\n'
        fi
        if ! out=$(run_tool "$root" ruff format --check "''${group_files[@]}" 2>&1); then
          errors+="[$root] ruff format:"$'\n'"$out"$'\n'
        fi
        if [[ -f "$root/pyproject.toml" ]]; then
          if ! out=$(run_tool "$root" mypy . 2>&1); then
            errors+="[$root] mypy:"$'\n'"$out"$'\n'
          fi
        else
          if ! out=$(run_tool "$root" mypy "''${group_files[@]}" 2>&1); then
            errors+="[$root] mypy:"$'\n'"$out"$'\n'
          fi
        fi
      done

      if [[ ''${#standalone_files[@]} -gt 0 ]]; then
        work_dir="''${cwd:-/}"
        if ! out=$(run_tool "$work_dir" ruff check --no-fix "''${standalone_files[@]}" 2>&1); then
          errors+="ruff check:"$'\n'"$out"$'\n'
        fi
        if ! out=$(run_tool "$work_dir" ruff format --check "''${standalone_files[@]}" 2>&1); then
          errors+="ruff format:"$'\n'"$out"$'\n'
        fi
        if ! out=$(run_tool "$work_dir" mypy "''${standalone_files[@]}" 2>&1); then
          errors+="mypy:"$'\n'"$out"$'\n'
        fi
      fi

      if [[ -n "$errors" ]]; then
        jq -n --arg errors "$errors" '{
          injectSteps: [{ systemMessage: { systemMessage: ("Python post-edit checks failed:\n" + $errors) } }]
        }'
      else
        printf '{}\n'
      fi
    '';
  };

  uvx = lib.getExe' pkgs.uv "uvx";

  ponytailSkills = lib.mapAttrs (name: _: "${ponytail}/skills/${name}") (
    lib.filterAttrs (_: type: type == "directory") (builtins.readDir "${ponytail}/skills")
  );

  mcpDocs = {
    adk-docs = {
      name = "AgentDevelopmentKit";
      url = "https://adk.dev/llms.txt";
    };
    pydantic-docs = {
      name = "PydanticDocs";
      url = "https://pydantic.dev/llms.txt";
    };
    langfuse-docs = {
      name = "LangfuseDocs";
      url = "https://langfuse.com/llms.txt";
    };
    docker-docs = {
      name = "DockerDocs";
      url = "https://docs.docker.com/llms.txt";
    };
    chainlit-docs = {
      name = "ChainlitDocs";
      url = "https://chainlit.io/llms.txt";
    };
    uv-docs = {
      name = "UVDocs";
      url = "https://docs.astral.sh/uv/llms.txt";
    };
    devenv-docs = {
      name = "DevenvDocs";
      url = "https://devenv.sh/llms-small.txt";
    };
  };
  opencodeMcp = {
    excalidraw = {
      type = "remote";
      url = "https://mcp.excalidraw.com";
      enabled = true;
    };
  }
  // lib.mapAttrs (_: doc: {
    type = "local";
    command = [
      uvx
      "--from"
      "mcpdoc"
      "--with"
      "mcp[cli]<2"
      "mcpdoc"
      "--urls"
      "${doc.name}:${doc.url}"
      "--transport"
      "stdio"
    ];
    enabled = true;
  }) mcpDocs;
  piMcp = {
    excalidraw = {
      url = "https://mcp.excalidraw.com";
      enabled = true;
    };
  }
  // lib.mapAttrs (_: doc: {
    command = uvx;
    args = [
      "--from"
      "mcpdoc"
      "--with"
      "mcp[cli]<2"
      "mcpdoc"
      "--urls"
      "${doc.name}:${doc.url}"
      "--transport"
      "stdio"
    ];
    enabled = true;
  }) mcpDocs;
in
{
  programs = {
    antigravity-cli = {
      enable = true;
      mutableSettings = true;
      settings = {
        colorScheme = "tokyo night";
      };
      permissions = {
        allow = [
          # Filesystem inspection
          "command(ls)"
          "command(ll)"
          "command(tree)"
          "command(pwd)"
          "command(stat)"
          "command(file)"
          "command(wc)"
          "command(du)"
          "command(df)"
          "command(realpath)"
          "command(readlink)"
          "command(which)"

          # Reading & searching
          "command(cat)"
          "command(head)"
          "command(tail)"
          "command(grep)"
          "command(rg)"
          "command(fd)"
          "command(find)"
          "command(jq)"
          "command(yq)"
          "command(diff)"
          "command(sort)"
          "command(uniq)"
          "command(cut)"
          "command(tr)"
          "command(echo)"

          # Git (read-only)
          "command(git status)"
          "command(git log)"
          "command(git show)"
          "command(git diff)"
          "command(git ls-files)"
          "command(git rev-parse)"
          "command(git blame)"
          "command(git describe)"
          "command(git remote -v)"

          # Python tooling
          "command(mypy)"
          "command(pytest)"
          "command(ruff)"
          "command(uv run mypy)"
          "command(uv run pytest)"
          "command(uv run ruff)"
        ];
        deny = [
          # Forbid reading/writing .env files (while still allowing .envrc)
          "read_file(.env)"
          "read_file(.env.*)"
          "read_file(**/.env)"
          "read_file(**/.env.*)"
          "command(regex:(^|[\\s/\"'=])\\.env(\\.[a-zA-Z0-9_-]+)?($|[\\s\"';|&]))"
        ];
      };
      mcpServers = piMcp;
      context.GEMINI = ./AGENTS.md;
      skills = {
        review = ./skills/review;
        test = ./skills/test;
        explain = ./skills/explain;

        # Matt Pocock's skills (grill-with-docs + wayfinder and their skill dependencies)
        grill-with-docs = "${mattpocock-skills}/skills/engineering/grill-with-docs";
        wayfinder = "${mattpocock-skills}/skills/engineering/wayfinder";
        grilling = "${mattpocock-skills}/skills/productivity/grilling";
        domain-modeling = "${mattpocock-skills}/skills/engineering/domain-modeling";
        research = "${mattpocock-skills}/skills/engineering/research";
        prototype = "${mattpocock-skills}/skills/engineering/prototype";
        setup-matt-pocock-skills = "${mattpocock-skills}/skills/engineering/setup-matt-pocock-skills";
      }
      // ponytailSkills;
    };

    pi-coding-agent = {
      enable = true;
      settings = {
        defaultModel = lib.mkDefault "openai/gpt-6-luna";
        defaultProvider = lib.mkDefault "openrouter";
        theme = "Tokyo Night Storm";
        packages = [
          "npm:pi-lens"
          "${ponytail}"
          "npm:pi-web-access"
          "npm:pi-simplify"
          "npm:@plannotator/pi-extension"
          "npm:@juicesharp/rpiv-ask-user-question"
          "npm:@juicesharp/rpiv-todo"
        ];
      };
      context = ./AGENTS.md;
    };

    opencode = {
      enable = true;
      cli = {
        theme = {
          name = "tokyonight";
        };
        keybinds = {
          leader = "ctrl+x";
        };
        attention = {
          notifications = true;
          sound = true;
          volume = 0.4;
          sound_pack = "opencode.default";
        };
      };
      settings = {
        model = "anthropic/claude-sonnet-4-6";
        small_model = "anthropic/claude-haiku-4-5";
        autoupdate = true;
        share = "manual";
        plugin = [
          "file://${ponytail}"
          "opencode-models-discovery"
        ];
        enabled_providers = lib.mkDefault [
          "openrouter"
        ];
        permission = {
          edit = {
            "*" = "ask";
            "*.json" = "allow";
            "*.md" = "allow";
            "*.py" = "allow";
            "*.tf" = "allow";
            "*.toml" = "allow";
            "*.yaml" = "allow";
            "*.yml" = "allow";
          };
          bash = {
            "*" = "ask";
            "git add *" = "allow";
            "git commit *" = "allow";
            "git diff *" = "allow";
            "git log *" = "allow";
            "git status *" = "allow";
            "grep *" = "allow";
            "head *" = "allow";
            "tail *" = "allow";
            "cat *" = "allow";
            "uv *" = "allow";
            "ls *" = "allow";
            "find *" = "allow";
          };
        };
        compaction = {
          auto = true;
          prune = true;
        };
        formatter = {
          jq = {
            command = [
              "jq"
              "."
            ];
            extensions = [ "json" ];
          };
          prettier-yaml = {
            command = [
              "prettier"
              "--parser"
              "yaml"
            ];
            extensions = [
              "yaml"
              "yml"
            ];
          };
          prettier-markdown = {
            command = [
              "prettier"
              "--parser"
              "markdown"
            ];
            extensions = [ "md" ];
          };
          ruff-format = {
            command = [
              "ruff"
              "format"
            ];
            extensions = [
              "py"
              "pyi"
            ];
          };
          ruff-check = {
            command = [
              "ruff"
              "check"
              "--fix"
            ];
            extensions = [
              "py"
              "pyi"
            ];
          };
        };
        instructions = [ ];
        mcp = opencodeMcp;
      };
      context = ./AGENTS.md;
      commands = {
        explain = ./opencode/commands/explain.md;
        review = ./opencode/commands/review.md;
        test = ./opencode/commands/test.md;
      };
    };
  };

  home.file = {

    # Pi
    ".pi/agent/mcp.json" = {
      enable = lib.mkDefault true;
      text = builtins.toJSON {
        mcpServers = config.programs.antigravity-cli.mcpServers;
      };
    };
    ".pi/agent/plannotator.json".text = lib.mkDefault (
      builtins.toJSON {
        phases.executing.model = {
          provider = "openrouter";
          id = "glm-5.3-flash";
        };
      }
    );
    ".pi/agent/themes/tokyonight-storm.json".source =
      "${pkgs.vimPlugins.tokyonight-nvim.src}/extras/pi/tokyonight_storm.json";
    ".local/bin/pyright".source = "${pyright}/bin/pyright";
    ".pi-lens/config.json".text = builtins.toJSON {
      lsp = {
        format.mode = "immediate";
        disabledServers = [
          "python"
          "python-jedi"
        ];
        servers.basedpyright = {
          name = "basedpyright";
          extensions = [
            ".py"
            ".pyi"
          ];
          command = "basedpyright-langserver";
          args = [ "--stdio" ];
          rootMarkers = [
            "pyproject.toml"
            "uv.lock"
            "setup.py"
            "setup.cfg"
            "requirements.txt"
            "Pipfile"
            ".venv"
            "venv"
          ];
        };
        serverOverrides.basedpyright.initializationOptions.basedpyright.analysis = {
          typeCheckingMode = "standard";
          diagnosticSeverityOverrides = {
            reportUnknownMemberType = "none";
            reportUnknownArgumentType = "none";
            reportUnknownVariableType = "none";
            reportUnknownParameterType = "none";
            reportUnknownLambdaType = "none";
            reportMissingTypeStubs = "none";
            reportMissingImports = "hint";
            reportAny = "none";
            reportExplicitAny = "none";
          };
        };
      };
    };

    # Antigravity global lifecycle hooks
    ".gemini/config/hooks.json".text = builtins.toJSON {
      python-post-edit = {
        PostToolUse = [
          {
            matcher = "edit_file|write_file";
            hooks = [
              {
                type = "command";
                command = "${agyPyRecord}/bin/agy-py-record";
                timeout = 10;
              }
            ];
          }
        ];
        PostInvocation = [
          {
            type = "command";
            command = "${agyPyCheck}/bin/agy-py-check";
            timeout = 60;
          }
        ];
      };
    };

    # Claude Code
    ".claude/settings.json".source = ./claude/settings.json;
    ".claude/hooks".source = ./claude/hooks;
    ".claude/CLAUDE.md".source = ./AGENTS.md;

    # Shared skills (Claude Code + OpenCode both read ~/.claude/skills/)
    ".claude/skills/review/SKILL.md".source = ./skills/review/SKILL.md;
    ".claude/skills/test/SKILL.md".source = ./skills/test/SKILL.md;
    ".claude/skills/explain/SKILL.md".source = ./skills/explain/SKILL.md;
  };
}
