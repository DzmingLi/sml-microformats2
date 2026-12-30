{
  description = "Read and write microformats2 with Standard ML";

  inputs = {
    html.url = "github:DzmingLi/sml-html";
    mlton-nix.follows = "html/mlton-nix";
    nixpkgs.follows = "html/nixpkgs";
  };

  outputs = { mlton-nix, html, ... }:
    mlton-nix.lib.mkProject ({ pkgs, system }: {
      name = "sml-microformats2";
      src = mlton-nix.lib.smlSources { root = ./.; };
      deps = [ html.packages.${system}.default ];
      devTools = [ pkgs.smlnj ];
      executables.example = { name = "mf2-example"; mlb = "example.mlb"; };
    });
}
