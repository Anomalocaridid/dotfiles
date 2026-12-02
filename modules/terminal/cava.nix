{
  flake.modules.homeManager.general =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      catppuccin.cava.transparent = true;

      programs.cava = {
        enable = true;
        settings = {
          general.sleep_timer = 1;
          output = {
            show_idle_bar_heads = false;
            orientation = "horizontal";
            # Rather than showing both channels, such that they mirror each other,
            # show the average of them as a single channel
            channels = "mono";
          };
          smoothing.monstercat = 1;
        };
      };

      # Systemd service for cava wallpaper
      # Foot is fast enough that `xdg.autostart.entries` is not viable
      # Based on wpaperd's service
      systemd.user.services.cavaWallpaper = {
        Install.WantedBy = [ config.wayland.systemd.target ];
        Unit = {
          Description = "Cava Wallpaper";
          ConditionEnvironment = "WAYLAND_DISPLAY";
          PartOf = [ config.wayland.systemd.target ];
          After = [ config.wayland.systemd.target ];
        };
        Service = {
          ExecStart = "${lib.getExe pkgs.windowtolayer} handlr launch x-scheme-handler/terminal -- --override=colors-dark.alpha=0 --override=colors-dark.blur=no --override=main.font=monospace:size=2 ${lib.getExe config.programs.cava.package}";
          Restart = "always";
        };
      };
    };
}
