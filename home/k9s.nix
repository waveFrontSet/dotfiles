{ pkgs, ... }:
let
  # Tokyo Night Storm palette (matches Kitty and Neovim)
  bg = "#24283b";
  bgDark = "#1f2335";
  selection = "#3b4261";
  fg = "#c0caf5";
  comment = "#565f89";
  blue = "#7aa2f7";
  cyan = "#7dcfff";
  green = "#9ece6a";
  magenta = "#bb9af7";
  orange = "#ff9e64";
  red = "#f7768e";
  yellow = "#e0af68";

  # Shared helper: handles both `containers` ($POD + $NAME) and `po` ($NAME) scopes
  kubectlLogs =
    flags:
    ''if [ -n "$POD" ]; then kubectl logs ${flags} --context "$CONTEXT" -n "$NAMESPACE" "$POD" -c "$NAME"; else kubectl logs ${flags} --context "$CONTEXT" -n "$NAMESPACE" "$NAME" --all-containers; fi'';
in
{
  home.packages = with pkgs; [
    ijq
  ];

  programs.k9s = {
    enable = true;

    settings.k9s = {
      liveViewAutoRefresh = true;
      ui = {
        skin = "tokyo-night-storm";
        logoless = true;
        splashless = true;
      };
      logger = {
        tail = 200;
        textWrap = true;
      };
    };

    plugins = {
      log-jq = {
        shortCut = "Shift-L";
        description = "Logs (jq + less)";
        scopes = [
          "po"
          "containers"
        ];
        command = "sh";
        background = false;
        args = [
          "-c"
          ''
            ${kubectlLogs "-f --tail=200"} | jq -R -C --unbuffered 'fromjson? // .' | less -R
          ''
        ];
      };

      log-ijq = {
        shortCut = "Ctrl-J";
        description = "Logs (interactive jq)";
        scopes = [
          "po"
          "containers"
        ];
        command = "sh";
        background = false;
        args = [
          "-c"
          ''
            ${kubectlLogs "--tail=1000"} | jq -R -c 'fromjson? // {raw: .}' | ijq
          ''
        ];
      };
    };

    skins.tokyo-night-storm = {
      k9s = {
        body = {
          fgColor = fg;
          bgColor = bg;
          logoColor = blue;
        };
        prompt = {
          fgColor = fg;
          bgColor = bgDark;
          suggestColor = magenta;
        };
        info = {
          fgColor = cyan;
          sectionColor = fg;
        };
        dialog = {
          fgColor = fg;
          bgColor = bgDark;
          buttonFgColor = fg;
          buttonBgColor = selection;
          buttonFocusFgColor = bgDark;
          buttonFocusBgColor = blue;
          labelFgColor = orange;
          fieldFgColor = fg;
        };
        frame = {
          border = {
            fgColor = selection;
            focusColor = blue;
          };
          menu = {
            fgColor = fg;
            keyColor = orange;
            numKeyColor = orange;
          };
          crumbs = {
            fgColor = bgDark;
            bgColor = blue;
            activeColor = magenta;
          };
          status = {
            newColor = cyan;
            modifyColor = magenta;
            addColor = green;
            errorColor = red;
            highlightColor = orange;
            killColor = comment;
            completedColor = comment;
          };
          title = {
            fgColor = fg;
            bgColor = bgDark;
            highlightColor = orange;
            counterColor = magenta;
            filterColor = cyan;
          };
        };
        views = {
          charts = {
            bgColor = "default";
            defaultDialColors = [
              blue
              magenta
            ];
            defaultChartColors = [
              blue
              green
            ];
          };
          table = {
            fgColor = fg;
            bgColor = bg;
            cursorFgColor = bgDark;
            cursorBgColor = blue;
            markColor = yellow;
            header = {
              fgColor = blue;
              bgColor = bg;
              sorterColor = orange;
            };
          };
          xray = {
            fgColor = fg;
            bgColor = bg;
            cursorColor = blue;
            cursorTextColor = bgDark;
            graphicColor = magenta;
            showIcons = false;
          };
          yaml = {
            keyColor = cyan;
            colonColor = magenta;
            valueColor = fg;
          };
          logs = {
            fgColor = fg;
            bgColor = bg;
            indicator = {
              fgColor = bgDark;
              bgColor = orange;
              toggleOnColor = green;
              toggleOffColor = comment;
            };
          };
        };
      };
    };
  };
}
