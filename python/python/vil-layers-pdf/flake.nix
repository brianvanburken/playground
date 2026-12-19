{
  description = "Render the layers of a Vial keyboard layout (.vil) as a printable A4 PDF";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-26.11";

  outputs =
    { nixpkgs, ... }:
    let
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAllSystems (pkgs: {
        default = pkgs.writeShellApplication {
          name = "vil-layers-pdf";
          runtimeInputs = [
            pkgs.python3
            pkgs.librsvg
          ];
          text = ''
            if [ $# -ne 2 ]; then
              echo "usage: vil-layers-pdf <layout.vil> <output.pdf>" >&2
              exit 1
            fi
            python3 -I ${./render_layers.py} "$1" /dev/stdout | rsvg-convert --format pdf --output "$2"
          '';
        };
      });

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = [
            pkgs.python3
            pkgs.librsvg
          ];
        };
      });
    };
}
