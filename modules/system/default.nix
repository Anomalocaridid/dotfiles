{
  flake.modules.nixos = {
    general = { pkgs, ... }: {
      boot.kernelPackages = pkgs.linuxKernel.packages.linux_xanmod_latest;
    };

    default = {
      time.timeZone = "America/New_York";
      # Select internationalisation properties.
      i18n.defaultLocale = "en_US.UTF-8";

      # Enable zswap to compress pages in RAM before using swap space
      boot.zswap.enable = true;
    };
  };
}
