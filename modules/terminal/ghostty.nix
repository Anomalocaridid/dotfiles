{
  flake.modules.homeManager.general =
    { config, ... }:
    {
      xdg.mimeApps.defaultApplications."x-scheme-handler/terminal" = "com.mitchellh.ghostty.desktop";

      programs.ghostty = {
        enable = true;
        settings = {
          theme = "catppuccin-${config.catppuccin.flavor}";
          window-decoration = false;
          background-opacity = 0.9;
          window-padding-color = "extend";
          confirm-close-surface = false;
          notify-on-command-finish = "unfocused";
          notify-on-command-finish-action = "notify";

          font-family = builtins.head config.fonts.fontconfig.defaultFonts.monospace;
          font-size = 11;
          font-feature = [
            "ss03" # Allow to use any case in all tags (e.g. [todo] and [ToDo] are rendered the same as [TODO])
            "ss08" # Double headed arrows and reverse arrows ligatures (>>=, -<<, ->>, >>-, ...)
            "ss09" # Asciitilde equal as not equal to ligature (~=)
            "ss10" # Approximately equal to and approximately not equal to ligatures (=~, !~)
            "ss11" # Equal and extra punctuation ligatures (|=, /=, ?=, &=, ...)
          ];
        };
      };
    };
}
