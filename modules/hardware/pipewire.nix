{
  flake.modules = {
    nixos.general = {
      # Needed for pipewire to work in real time
      security.rtkit.enable = true;

      # Enable sound.
      services.pipewire = {
        enable = true;
        alsa = {
          enable = true;
          support32Bit = true;
        };
        pulse.enable = true;
      };
    };

    homeManager.general = { pkgs, ... }: {
      # Graphical audio controller
      home.packages = with pkgs; [ pavucontrol ];
    };
  };
}
