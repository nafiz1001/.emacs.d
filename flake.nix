{
  description = "Development shell for the Python tools of this Emacs configuration";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems
        (system: f nixpkgs.legacyPackages.${system});

      # Type stubs of LibreOffice UNO for lisp/xlsx-diff/xlsx_calc_compare.py.
      # nixpkgs does not package them.  The hashes are the sha256 of the
      # wheels on PyPI.
      unoStubs = ps:
        let
          types-uno-script = ps.buildPythonPackage rec {
            pname = "types-uno-script";
            version = "0.1.1";
            format = "wheel";
            src = ps.fetchPypi {
              pname = "types_uno_script";
              inherit version;
              format = "wheel";
              dist = "py3";
              python = "py3";
              hash = "sha256-CS9xC9GHgllX7GfuG9LI9wlLTUpyiWbnDThwI5ZWQHo=";
            };
          };
          types-unopy = ps.buildPythonPackage rec {
            pname = "types-unopy";
            version = "2.0.0";
            format = "wheel";
            src = ps.fetchPypi {
              pname = "types_unopy";
              inherit version;
              format = "wheel";
              dist = "py3";
              python = "py3";
              hash = "sha256-dIZzNiM4hRCI16uItREyxfQqTlZgClXCdEi0QyewI78=";
            };
            dependencies = [ types-uno-script ];
          };
        in [ types-unopy ];
    in {
      devShells = forAllSystems (pkgs: {
        # lisp/xlsx-diff/xlsx_diff.py needs openpyxl.  pytest runs
        # its tests.  basedpyright type-checks the Python files
        # (AGENTS.md, pyrightconfig.json).
        default = pkgs.mkShell {
          packages = [
            (pkgs.python3.withPackages (ps: [ ps.openpyxl ps.pytest ] ++ unoStubs ps))
            pkgs.basedpyright
          ];
        };
      });
    };
}
