{
  description = "minicaml: a teaching implementation of a subset of OCaml";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      nixpkgs,
      flake-utils,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        clangWrapper = pkgs.clangStdenv.cc;

        wrapCC =
          name: target:
          pkgs.writeShellScriptBin name ''
            is_cxx=0
            for arg in "$@"; do
              case "$arg" in
                *.cc|*.cpp|*.cxx|-xc++|-std=c++*) is_cxx=1; break ;;
              esac
            done
            if [ "$is_cxx" -eq 1 ]; then
              exec ${target} "$@" -std=c++17
            else
              exec ${target} "$@"
            fi
          '';

        wrapCXX =
          name: target:
          pkgs.writeShellScriptBin name ''
            exec ${target} "$@" -std=c++17
          '';
      in
      {
        devShells.default = pkgs.mkShell.override { stdenv = pkgs.clangStdenv; } {
          packages = with pkgs; [
            (wrapCC "clang" "${clangWrapper}/bin/clang")
            (wrapCC "cc" "${clangWrapper}/bin/clang")
            (wrapCC "gcc" "${clangWrapper}/bin/clang")
            (wrapCXX "clang++" "${clangWrapper}/bin/clang++")
            (wrapCXX "c++" "${clangWrapper}/bin/clang++")
            (wrapCXX "g++" "${clangWrapper}/bin/clang++")
            pkg-config
            autoconf
            openssl
            libffi
            opam
            just
            gmp
            zlib
          ];

          buildInputs = with pkgs; [
            llvmPackages.libcxx
          ];

          NIX_CFLAGS_COMPILE = "-Wno-error=int-conversion -Wno-error=incompatible-pointer-types";
          NIX_LDFLAGS = pkgs.lib.optionalString pkgs.stdenv.isDarwin "-lc++";

          shellHook = ''
            if [ ! -d "$HOME/.opam" ]; then
              opam init --bare --no-setup -y
            fi

            if ! opam switch list --short 2>/dev/null | grep -qx "5.2.0+ox"; then
              opam switch create 5.2.0+ox \
                --repos ox=git+https://github.com/oxcaml/opam-repository.git,default \
                --no-install -y
            fi

            eval $(opam env --switch=5.2.0+ox --set-switch)

            if ! opam pin list --short | grep -qx minicaml; then
              opam pin add -yn minicaml . --with-dev-setup
              opam install -y --deps-only --with-dev-setup minicaml
            fi
          '';
        };
      }
    );
}
