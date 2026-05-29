{
  description = "Flake for deploying tinsel";

  inputs = {
    # Nixpkgs commit after 25.11 which contains lein 2.12.0
    nixpkgs.url = "github:nixos/nixpkgs/afc8ba0c7762ee679f1773e5c3c4b3396847fa09";
  };

  outputs = { self, nixpkgs, ... }@inputs:
    let
      supportedSystems = [ "aarch64-linux" "aarch64-darwin" "x86_64-linux" ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in {
      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; config.allowUnfree = true; };
        in {
          default = pkgs.mkShell {
            buildInputs = [
              (pkgs.leiningen.override { jdk = pkgs.openjdk25; })
              pkgs.gnupg
            ];
          };
        }
      );
    };
}
