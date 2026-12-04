{
  description = "Development shell for the Python tools of this Emacs configuration";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems
        (system: f nixpkgs.legacyPackages.${system});
    in {
      devShells = forAllSystems (pkgs: {
        # lisp/xlsx-diff/xlsx_textconv.py needs openpyxl.  pytest runs
        # its tests.
        default = pkgs.mkShell {
          packages = [
            (pkgs.python3.withPackages (ps: [ ps.openpyxl ps.pytest ]))
          ];
        };
      });
    };
}
