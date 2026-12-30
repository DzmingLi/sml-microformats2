{
  description = "Read and write microformats2 with Standard ML";

  inputs = {
    html.url = "github:DzmingLi/sml-html";
    nixpkgs.follows = "html/nixpkgs";
  };

  outputs = { self, nixpkgs, html }:
    let
      forSystems = nixpkgs.lib.genAttrs (builtins.attrNames html.packages);
    in {
      packages = forSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          src = pkgs.lib.cleanSourceWith {
            src = ./.;
            filter = path: type: type == "regular" &&
              (pkgs.lib.hasSuffix ".sml" path || pkgs.lib.hasSuffix ".mlb" path);
          };
          # linkFarm exposes its directory map as entries, including transitive dependencies.
          library = pkgs.linkFarm "sml-microformats2" (html.packages.${system}.default.entries // {
            sml-microformats2 = src;
          });
        in {
          default = library;
          example = pkgs.runCommand "mf2-example" { } ''
            mkdir -p "$out/bin"
            ${pkgs.mlton}/bin/mlton -output "$out/bin/mf2-example" ${library}/sml-microformats2/example.mlb
          '';
        });

      checks = forSystems (system: { inherit (self.packages.${system}) example; });
      devShells = html.devShells;
    };
}
