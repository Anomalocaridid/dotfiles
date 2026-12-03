{ config, ... }:
{
  flake.modules = {
    nixos.general = { pkgs, ... }: {
      programs.fish = {
        # Need to enable fish at system level to use as shell
        enable = true;
        # Translate bash scripts into fish rather than wrapping them with foreign-env, which is slower
        useBabelfish = true;
      };

      # Set fish as user shell
      users.users.${config.flake.meta.username}.shell = pkgs.fish;
    };

    homeManager.general =
      {
        config,
        lib,
        pkgs,
        ...
      }:
      {
        programs.fish = {
          enable = true;
          functions = {
            fish_greeting =
              let
                lolcat = lib.getExe pkgs.lolcat;
              in
              # fish
              ''
                # Ascii Terminal greeting. 
                # Shows Linux distro and version in rainbow ascii art.
                echo -en "\e[1m"
                ${lib.getExe pkgs.lsb-release} --description --short | 
                  tr --delete '"' |
                  ${lib.getExe pkgs.toilet} \
                    --termwidth \
                    --font smslant \
                    --filter border \
                    --directory ${pkgs.figlet}/share/figlet |
                    ${lolcat}
                echo -e "\e[1m Welcome back, $USER!\e[0m" |
                  ${lolcat}
              '';
            fish_user_key_bindings = # fish
              ''
                # Vi keybindings
                # fish_vi_key_bindings
                # Workaround to make autopair plugin work
                set -g fish_key_bindings fish_vi_key_bindings
                  
                # Make Ctrl+Z also bring program to foreground
                bind \cz --mode insert 'fg 2>/dev/null; commandline -f repaint'
              '';
          };
          interactiveShellInit = # fish
            ''
              # Use fish for `nix develop`
              ${lib.getExe pkgs.nix-your-shell} fish | source
            '';
          shellInit = # fish
            ''
              # Initialize batpipe
              eval (${lib.getExe pkgs.bat-extras.batpipe})

              # fzf-fish settings
              # width=20 so delta decorations don't wrap around small fzf preview pane
              # also disable side-by-side
              set --global fzf_diff_highlighter DELTA_FEATURES="+" delta --paging=never --width=20
            '';
          # Pipe every command run with --help through bat
          shellAbbrs."--help" = {
            position = "anywhere";
            expansion = "--help | bat --plain --language=help";
          };
          plugins =
            (map
              (name: {
                inherit name;
                src = pkgs.fishPlugins.${name}.src;
              })
              [
                "autopair"
                "exercism-cli-fish-wrapper"
                "fish-bd"
                "fish-you-should-use"
                "fzf-fish"
                "plugin-sudope"
              ]
            )
            # Bundle plugins with dependencies without installing the dependencies globally
            ++ [
              {
                name = "grc";
                src = pkgs.runCommand "grc.fish" { } ''
                  cp -r --no-preserve=all ${pkgs.fishPlugins.grc.src} $out

                  substituteInPlace $out/conf.d/grc.fish \
                    --replace-fail "type -q grc" "type -q ${lib.getExe pkgs.grc}"

                  substituteInPlace $out/functions/grc.wrap.fish \
                    --replace-fail "command grc" "command ${lib.getExe pkgs.grc}"
                '';
              }
              {
                name = "done";
                src = pkgs.runCommand "done.fish" { } ''
                  cp -r --no-preserve=all ${pkgs.fishPlugins.done.src} $out

                  substituteInPlace $out/conf.d/done.fish \
                    --replace-fail "jq" "${lib.getExe pkgs.jq}" \
                    --replace-fail "notify-send" "${lib.getExe' pkgs.libnotify "notify-send"}"
                '';
              }
            ];
        };
      };
  };
}
