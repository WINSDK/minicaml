{
  description = "minicaml: a teaching implementation of a subset of OCaml";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    { nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        ocamlPackages = pkgs.ocamlPackages;
        deps = with ocamlPackages; [
          core
          core_unix
          ppx_jane
          angstrom
        ];
      in
      {
        packages.default = ocamlPackages.buildDunePackage {
          pname = "minicaml";
          version = "0.1.0";
          src = ./.;
          duneVersion = "3";
          buildInputs = deps;
        };

        devShells.default = pkgs.mkShell {
          packages =
            with ocamlPackages;
            [
              ocaml
              dune_3
              findlib
              ocaml-lsp
              ocamlformat
              utop
            ]
            ++ deps;
        };
      }
    );
}
