{
  description = "Find Cheap Restaurants";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/master";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "aarch64-darwin" "x86_64-darwin" "x86_64-linux" "aarch64-linux" ];
      forAll = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});
    in {
      devShells = forAll (pkgs: {
        # Elm and elm-format come from package.json, so CI and Docker get the
        # same versions.
        default = pkgs.mkShell { packages = [ pkgs.bun ]; };
      });
    };
}
