{
  description = "AdventOfCode runner";
  inputs.flake-parts.url = "github:hercules-ci/flake-parts";

  outputs = inputs@{ self, nixpkgs, flake-parts }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "x86_64-darwin" ];

      flake.overlays.default = (_final: prev: rec {
        aoc = prev.haskell.lib.justStaticExecutables haskellPackages.aoc;

        haskellPackages = prev.haskellPackages.override (old: {
          overrides = nixpkgs.lib.composeExtensions
            (old.overrides or (_: _: {}))
            (_hfinal: hprev: {
              aoc = hprev.developPackage { name = "aoc"; root = self; };
            });
        });
      });

      perSystem = { system, pkgs, ... }:
        let
          mkApp = drv: {
            type = "app";
            program = "${drv}/bin/${drv.name}";
          };

          generate-sources = pkgs.writeShellScriptBin "generate-sources" ''
            export PATH="${pkgs.lib.makeBinPath [ pkgs.coreutils ]}:$PATH"
            ${pkgs.lib.readFile ./scripts/generate-sources.sh}
          '';

          aoc-wait =
            let
              deps = with pkgs; [
                coreutils
                inotify-tools
                generate-sources
              ];
            in pkgs.writeShellScriptBin "aoc-wait" ''
              export PATH="${pkgs.lib.makeBinPath deps}:$PATH"
              ${pkgs.lib.readFile ./scripts/aoc-wait.sh}
            '';
        in {
          _module.args.pkgs = import nixpkgs {
            inherit system;
            overlays = [ self.overlays.default ];
          };

          packages.default = pkgs.aoc;
          apps.generate-sources = mkApp generate-sources;
          apps.aoc-wait = mkApp aoc-wait;
        };
    };
}
