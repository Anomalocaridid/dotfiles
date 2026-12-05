{ inputs, ... }: {
  flake-file.inputs.kuina = {
    url = "git+https://codeberg.org/eviefp/kuina.git";
    inputs.nixpkgs.follows = "nixpkgs";
  };

  flake.modules = {
    nixos.general = {
      nixpkgs.overlays = [ inputs.kuina.overlays.default ];
    };

    homeManager.general = { config, ... }: {
      imports = [ inputs.kuina.homeModules.kuina ];

      config.programs.kuina = {
        enable = true;
        enableFishIntegration = true;

        theme =
          let
            palette = config.catppuccin.sources.parsedPalette;
          in
          {
            blue = palette.blue.hex;
            cyan = palette.sky.hex;
            green = palette.green.hex;
            # Overlay 1 chosen for grey just because it is the closest to default
            grey = palette.overlay1.hex;
            magenta = palette.mauve.hex;
            orange = palette.peach.hex;
            pink = palette.pink.hex;
            purple = palette.lavender.hex;
            red = palette.red.hex;
            yellow = palette.yellow.hex;
          };
      };
    };
  };
}
