{
  description = "Advent of Code 2026 in OCaml";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs =
    { nixpkgs, ... }:
    let
      inherit (nixpkgs) lib;

      forSystem =
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          ocamlPackages = pkgs.ocaml-ng.ocamlPackages_5_5;

          buildInputs = with ocamlPackages; [ core ];

          nativeBuildInputs = with ocamlPackages; [
            ocaml
            dune_3
            findlib
          ];

          devTools = with ocamlPackages; [
            utop
            ocamlformat
          ];
        in
        {
          packages.default = ocamlPackages.buildDunePackage {
            pname = "aoc2026";
            version = "0.0.1";
            duneVersion = "3";
            src = ./.;
            strictDeps = true;

            inherit nativeBuildInputs buildInputs;

            meta.mainProgram = "day02";
          };

          devShells.default = pkgs.mkShell {
            inherit nativeBuildInputs;
            buildInputs = buildInputs ++ devTools;
          };
        };

      allSystems = lib.genAttrs lib.systems.flakeExposed forSystem;
    in
    {
      packages = lib.mapAttrs (_: v: v.packages) allSystems;
      devShells = lib.mapAttrs (_: v: v.devShells) allSystems;
    };
}
