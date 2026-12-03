{ inputs, ... }:
{
  flake-file.inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";

    # Use nix-index without having to generate the database locally
    nix-index-database = {
      url = "github:Mic92/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Nix wrapper that pipes output to nix output monitor
    nix-monitored = {
      url = "github:ners/nix-monitored";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  flake.modules = {
    nixos = {
      # Separate to work around issue with registry conflict with 1ksunny
      general = { lib, ... }: {
        # Set system registry to flake inputs
        # Remove non flake inputs, which cause errors
        # Flakes have an attribute _type, which equals "flake"
        # while non-flakes lack this attribute
        nix.registry = lib.pipe inputs [
          (lib.filterAttrs (_: flake: lib.attrsets.hasAttr "_type" flake))
          (lib.mapAttrs (_: flake: { inherit flake; }))
        ];
      };

      default = { config, pkgs, ... }: {
        imports = [ inputs.nix-monitored.nixosModules.default ];

        nixpkgs.overlays = [
          (_: prev: {
            # Use Lix in supported tools
            inherit (prev.lixPackageSets.latest)
              nixpkgs-review
              nix-direnv
              nix-eval-jobs
              nix-fast-build
              colmena
              ;

            # Get rid of missing experimental-features warnings
            comma = prev.comma.override { nix = config.nix.package; };
          })
        ];

        nix = {
          monitored = {
            enable = true;

            # Use Lix
            package = pkgs.nix-monitored.override { nix = pkgs.lixPackageSets.latest.lix; };

            # Notifications are redundant with fish's done plugin
            notify = false;
          };

          settings = {
            experimental-features = [
              "nix-command"
              "flakes"
            ];
            auto-optimise-store = true;
            repl-overlays = [ ./_repl-overlay.nix ]; # Lix-specific setting
            # Suppresses warnings caused by use of `nixConfig`
            # Assumes substituters will be put in nix config anyways
            accept-flake-config = false;
          };

          gc = {
            automatic = true;
            dates = "weekly";
            options = "--delete-older-than 14d";
          };

          # Do not use channels
          # Mainly needed to get rid of an annoying warning about channels not existing
          channel.enable = false;
        };

        # This value determines the NixOS release from which the default
        # settings for stateful data, like file locations and database versions
        # on your system were taken. It‘s perfectly fine and recommended to leave
        # this value at the release version of the first install of this system.
        # Before changing this value read the documentation for this option
        # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
        system.stateVersion = "22.11"; # Did you read the comment?
      };
    };

    homeManager = {
      general = {
        imports = [ inputs.nix-index-database.homeModules.nix-index ];

        # Use nix-index to locate missing commands
        programs = {
          nix-index.enable = true;
          nix-index-database.comma.enable = true;
        };
      };

      default = { osConfig, ... }: {
        # DON'T TOUCH
        # Use system-level stateVersion
        home.stateVersion = osConfig.system.stateVersion;
      };
    };
  };
}
