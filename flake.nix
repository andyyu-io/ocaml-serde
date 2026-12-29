{
  description = "Serialization framework for OCaml";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" "x86_64-darwin" ];
      perSystem = { config, self', inputs', pkgs, system, ... }:
        let
          inherit (pkgs) ocamlPackages mkShell;
          inherit (ocamlPackages) buildDunePackage;
          version = "0.0.1+dev";
        in
          {
            devShells = {
              default = mkShell {
                buildInputs = [ ocamlPackages.utop ];
                inputsFrom = [
                  self'.packages.serde_derive
                  self'.packages.default
                  self'.packages.serde_yojson
                  self'.packages.serde_sexp
                ];
              };
            };

            packages = {
              default = buildDunePackage {
                inherit version;
                pname = "serde";
                src = ./.;
              };
              serde_derive = buildDunePackage {
                inherit version;
                pname = "serde_derive";
                propagatedBuildInputs = [
                  self'.packages.default
                  ocamlPackages.ppxlib
                ];
                src = ./.;
              };
              serde_yojson = buildDunePackage {
                inherit version;
                pname = "serde_yojson";
                propagatedBuildInputs = [
                  self'.packages.default
                  ocamlPackages.yojson
                ];
                src = ./.;
              };
              serde_sexp = buildDunePackage {
                inherit version;
                pname = "serde_sexp";
                propagatedBuildInputs = [
                  self'.packages.default
                  ocamlPackages.sexplib0
                ];
                src = ./.;
              };
            };
          };
    };
}
