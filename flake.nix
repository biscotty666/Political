{
  description = "A basic flake providing a devShell";

  outputs =
    { ... }:
    let
      inherit (import ./.tack) nixpkgs;
      # system = "x86_64-linux";
      # pkgs = import nixpkgs {
      #   inherit system;
      # };

    in
    {
      devShells = builtins.mapAttrs (system: pkgs: {
        default = pkgs.mkShell {
          packages = builtins.attrValues {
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
              censusapi
              codetools
              crsuggest
              collapse
              dendextend
              effects
              ggrepel
              ggspatial
              gt
              gtsummary
              haven
              here
              hexbin
              intergraph
              jtools
              kableExtra
              kit
              labelled
              leaflet
              memisc
              microbenchmark
              naniar
              network
              networkDynamic
              quanteda
              quanteda_textstats
              quanteda_textplots
              readtext
              reshape
              seededlda
              sf
              sjPlot
              smacof
              sna
              srvyr
              styler
              survey
              tidycensus
              tidyverse
              tsna
              WDI
              webshot2
              zeallot
              ;
          };
        };
      }) nixpkgs.legacyPackages;
    };
}
