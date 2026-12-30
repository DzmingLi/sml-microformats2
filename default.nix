{ pkgs ? import <nixpkgs> { }
, smlnj ? pkgs.smlnj
, html ? import ../sml-html { inherit pkgs smlnj; }
}:
let
  inherit (pkgs) lib;
  src = lib.cleanSourceWith {
    src = ./.;
    filter = path: type: type == "regular" &&
      (lib.hasSuffix ".sml" path || lib.hasSuffix ".mlb" path);
  };

  # Preserve the sibling paths used by both MLB files, including transitive dependencies.
  sources = html.sources // { sml-microformats2 = "${src}"; };
in (pkgs.linkFarm "sml-microformats2" sources) // { inherit sources; }
