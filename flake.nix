{
  description = "A basic flake providing a devShell";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
  };

  outputs =
    { nixpkgs, ... }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
      };
      myPackages = {
        anesr = pkgs.rPackages.buildRPackage {
          name = "anesr";
          src = pkgs.fetchFromGitHub {
            owner = "jamesmartherus";
            repo = "anesr";
            rev = "21a6c66b1467c73d994700ae14ba72fb7d9c11cb";
            sha256 = "+JndQFpSimPOtaDpVt0hllXL48XUd0lL74FYUkH4PRU=";
          };
          # propagatedBuildInputs = with pkgs.rPackages; [
          # ];
        };
      };

    in
    {
      devShells = builtins.mapAttrs (system: pkgs: {
        default = pkgs.mkShell {
          packages = builtins.attrValues {
            inherit (myPackages) anesr;
            inherit (pkgs)
              R
              quarto
              chromium
              pandoc
              rstudio
              texliveMedium
              ;
            inherit (pkgs.rPackages)
              car
              cartogram
              codetools
              crsuggest
              collapse
              dendextend
              effects
              ggrepel
              ggspatial
              gt
              haven
              jtools
              kableExtra
              kit
              leaflet
              memisc
              microbenchmark
              quanteda
              quanteda_textstats
              quanteda_textplots
              readtext
              seededlda
              sf
              sjPlot
              smacof
              styler
              survey
              tidycensus
              tidyverse
              WDI
              webshot2
              zeallot
              ;
          };
        };
      }) nixpkgs.legacyPackages;
    };
}
