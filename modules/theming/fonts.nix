{
  flake.modules = {
    nixos.general = { pkgs, ... }: {
      fonts = {
        packages = with pkgs; [ maple-mono.NF ];

        fontconfig = {
          defaultFonts = rec {
            serif = monospace;
            sansSerif = monospace;
            monospace = [ "Maple Mono NF" ];
          };
          localConf = # xml
            ''
              <match target="font">
                <test name="family" compare="contains">
                  <string>Maple Mono NF</string>
                </test>
                <edit name="fontfeatures" mode="append">
                  <string>"ss03"</string> <!-- Allow to use any case in all tags (e.g. [todo] and [ToDo] are rendered the same as [TODO]) -->
                  <string>"ss08"</string> <!-- Double headed arrows and reverse arrows ligatures (>>=, -<<, ->>, >>-, ...) -->
                  <string>"ss09"</string> <!-- Asciitilde equal as not equal to ligature (~=) -->
                  <string>"ss10"</string> <!-- Approximately equal to and approximately not equal to ligatures (=~, !~) -->
                  <string>"ss11"</string> <!-- Equal and extra punctuation ligatures (|=, /=, ?=, &=, ...) -->
                </edit>
              </match>
            '';
        };
      };
    };

    homeManager.general = { osConfig, ... }: {
      fonts.fontconfig.defaultFonts = osConfig.fonts.fontconfig.defaultFonts;
    };
  };
}
