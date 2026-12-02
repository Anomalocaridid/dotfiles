{
  flake.modules.homeManager.general = { lib, pkgs, ... }: {
    xdg.mimeApps.defaultApplications."x-scheme-handler/terminal" = "foot.desktop";

    programs.foot = {
      enable = true;

      settings = {
        # Make it possible for a fullscreen window to have a transparent background
        # Needed for cava wallpaper using windowtolayer
        # NOTE: Requires a patch that might not make it upstream
        main.transparent-fullscreen = "yes";

        colors-dark = {
          # Make background only 90% opaque
          alpha = 0.9;

          # Make all cells with the same RGB value as background transparent
          alpha-mode = "all";

          # Enable support for blurring via `ext-background-effect-v1` wayland protocol
          blur = "yes";
        };

        tweak = {
          # Enable font ligatures
          ligatures = "yes";

          # Disable check to ensure font is monospace for slightly faster startup times
          font-monospace-warn = "no";
        };
      };

      package =
        (pkgs.foot.override {
          # Patch to support ligatures
          # TODO: Remove when https://codeberg.org/dnkl/fcft/pulls/116 is merged and fcft makes a new release
          fcft = pkgs.fcft.overrideAttrs (oldAttrs: {
            patches = (oldAttrs.patches or [ ]) ++ [
              (pkgs.fetchpatch {
                name = "fcft-foot-ligature-support.patch";
                url = "https://codeberg.org/barsmonster/fcft/commit/b023dbd779bd6d7aceee09f19c8898d1084036af.patch";
                hash = "sha256-j5nB0xw5nNo8znjIVbTsW/txwnNqW/0uUZ+FrqWphog=";
              })
            ];
          });
        }).overrideAttrs
          (oldAttrs: {
            patches = (oldAttrs.patches or [ ]) ++ [
              # Patch to support ligatures
              # TODO: Remove when https://codeberg.org/dnkl/foot/pulls/2278 is merged and foot makes a new release
              (pkgs.fetchpatch {
                name = "foot-ligatures.patch";
                url = "https://codeberg.org/barsmonster/foot/commit/4858b3db7bf8356f37393c7303f596c798d1f21c.patch";
                hash = "sha256-JodUTh50S0GT+LhyiwW3+511nRiuehe2x5k3HYDaquE=";
              })

              # Patch to support xdg-terminal-exec in desktop file
              # TODO: Remove when https://codeberg.org/dnkl/foot/pulls/2414 is merged and foot makes a new release
              (pkgs.fetchpatch {
                name = "foot-xdg-terminal-exec-support.patch";
                url = "https://codeberg.org/minionflo/foot/commit/08329521356cc7863840e2dbcc265b0585f85a60.patch";
                hash = "sha256-H+2njhJ6rnviTHXyly4lSf3QiicqL0dP8kciKeFr6bA=";
              })

              # Patch to add a fullscreen transparency option to foot
              # I understand why it's not in foot, but I just want to overlay my wallpaper with a cava visualizer, man
              # Related PR: https://codeberg.org/dnkl/foot/pulls/1424
              (pkgs.fetchurl {
                name = "foot-fullscreen-transparency.patch";
                url = "https://codeberg.org/fazzi/foot/commit/adc60c518e604375f286db7512a3b7aea65a28ff.patch";
                hash = "sha256-IMYG7fnXh6u19F78n9Jr6EQ2Ala5y6jQWlewNXy7Awo=";
              })
            ];
          });
    };
  };
}
