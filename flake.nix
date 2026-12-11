{
  description = "AdventOfCode runner";
  inputs.flake-parts.url = "github:hercules-ci/flake-parts";

  outputs = inputs@{ self, nixpkgs, flake-parts }:
    let
      inherit (nixpkgs) lib;

      # Every year that has a package in ./years, e.g. [ "2018" "2019" ... ].
      years = lib.filter
        (year: builtins.pathExists (./years + "/${year}/package.yaml"))
        (lib.attrNames (lib.filterAttrs (_: type: type == "directory")
                                        (builtins.readDir ./years)));

      # The project's source, limited to the given paths (relative to the
      # project root), so a change in one package doesn't rebuild the others.
      #
      # This uses builtins.path, rather than lib.cleanSourceWith, because
      # callCabal2nix would otherwise strip everything but package.yaml before
      # running hpack, which then can't find the shared defaults.yaml.
      sourceOf = paths: builtins.path {
        name = "aoc-source";
        path = ./.;
        filter = path: _type:
          let rel = lib.removePrefix (toString ./. + "/") (toString path);
          in lib.any (p: rel == p
                         || lib.hasPrefix "${p}/" rel
                         || lib.hasPrefix "${rel}/" p) paths;
      };

      # A package in a subdirectory. Its package.yaml refers to defaults.yaml,
      # so the source is the project root, with the package as a subpath.
      subPackage = hpkgs: name: dir:
        hpkgs.callCabal2nixWithOptions name
          (sourceOf [ "defaults.yaml" dir ])
          "--subpath ${dir}"
          { };

      # The `aoc` executable's package, with only the given years enabled.
      aocWith = hpkgs: enabled:
        hpkgs.callCabal2nixWithOptions "aoc"
          (sourceOf [ "defaults.yaml" "package.yaml" "app" ])
          (lib.concatMapStringsSep " "
            (year: "--flag=${lib.optionalString (!lib.elem year enabled) "-"}y${year}")
            years)
          { };
    in
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" "x86_64-darwin" ];

      flake.overlays.default = (_final: prev: rec {
        aoc = aocWithYears years;

        # The `aoc` executable, with only the given years' solutions. e.g.:
        #   pkgs.aocWithYears [ "2022" "2026" ]
        aocWithYears = enabled:
          prev.haskell.lib.justStaticExecutables (aocWith haskellPackages enabled);

        haskellPackages = prev.haskellPackages.override (old: {
          overrides = lib.composeExtensions
            (old.overrides or (_: _: {}))
            (hfinal: _hprev: {
              aoc = aocWith hfinal years;
              aoc-core = subPackage hfinal "aoc-core" "core";
            } // lib.listToAttrs (map
              (year: lib.nameValuePair "aoc-y${year}"
                                       (subPackage hfinal "aoc-y${year}" "years/${year}"))
              years));
        });
      });

      perSystem = { system, pkgs, ... }:
        let
          mkApp = drv: {
            type = "app";
            program = "${drv}/bin/${drv.name}";
          };

          generate-sources = pkgs.writeShellScriptBin "generate-sources" ''
            export PATH="${with pkgs; lib.makeBinPath [ coreutils diffutils gnugrep gnused ]}:$PATH"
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

          # `nix build` builds every year; `nix build .#y2026` builds just one.
          packages = { default = pkgs.aoc; } // lib.listToAttrs (map
            (year: lib.nameValuePair "y${year}" (pkgs.aocWithYears [ year ]))
            years);

          # Development environment, with HLS built for this project's GHC.
          devShells.default = pkgs.haskellPackages.shellFor {
            packages = hp: [ hp.aoc hp.aoc-core ] ++ map (year: hp."aoc-y${year}") years;
            nativeBuildInputs = with pkgs; [
              cabal-install
              haskell-language-server
            ];
          };
          apps.generate-sources = mkApp generate-sources;
          apps.aoc-wait = mkApp aoc-wait;
        };
    };
}
