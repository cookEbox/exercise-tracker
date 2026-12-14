{
  description = "Exercise Tracker - Miso/GHC JavaScript app";

  nixConfig = {
    extra-substituters = [ "https://haskell-miso-cachix.cachix.org" ];
  };

  inputs.miso.url = "github:dmjio/miso";

  outputs = { self, miso }:
    miso.inputs.flake-utils.lib.eachSystem [ "x86_64-linux" ] (system:
      let
        pkgs = import miso.inputs.nixpkgs {
          inherit system;
          overlays = [ miso.overlays.default ];
        };

        jsHaskell = pkgs.pkgsCross.ghcjs.haskell.packages.ghc9141;
        jsExecutable = jsHaskell.callCabal2nix "exercise-tracker" ./frontend { };

        website = pkgs.runCommand "exercise-tracker-website" { } ''
          mkdir -p "$out"
          cp -r ${./frontend/static}/. "$out/"
          test -s "${jsExecutable}/bin/exercise-tracker.jsexe/all.js"
          cp "${jsExecutable}/bin/exercise-tracker.jsexe/all.js" "$out/index.js"
        '';

        serve = pkgs.writeShellApplication {
          name = "exercise-tracker-serve";
          runtimeInputs = [ pkgs.http-server ];
          text = ''
            echo 'Open Exercise Tracker at http://127.0.0.1:8080/'
            exec http-server "${website}" -a 127.0.0.1 -p 8080 -c-1
          '';
        };

        watch =
          let
            config = pkgs.writeText "modd.conf" ''
              frontend/** flake.nix flake.lock {
                prep: nix build -L '.#site' --out-link .watch/build >.watch/build.log 2>&1 || (cat .watch/build.log >&2; exit 1)
                prep: rsync -rc --delete --chmod=u+w .watch/build/ .watch/site/
                daemon: devd -m -q -p 8080 .watch/site
              }
            '';
          in
          pkgs.writeShellApplication {
            name = "exercise-tracker-watch";
            runtimeInputs = with pkgs; [ coreutils nix modd devd rsync ];
            text = ''
              mkdir -p .watch
              echo 'Open Exercise Tracker at http://127.0.0.1:8080/'
              exec modd --noconf -f ${config}
            '';
          };

        fix-whitespace = pkgs.writeShellApplication {
          name = "fix-whitespace";
          runtimeInputs = with pkgs; [
            git
            findutils
            python3Packages.pre-commit-hooks
          ];
          text = ''
            root=$(git rev-parse --show-toplevel)
            cd "$root"

            git diff HEAD --name-only --diff-filter=ACMR -z \
              -- '*.hs' '*.nix' '*.cabal' |
              xargs -0 -r trailing-whitespace-fixer --
          '';
        };

        developmentShell = pkgs.mkShell {
          name = "exercise-tracker-js";
          inputsFrom = [
            miso.devShells.${system}.ghcjs
            miso.devShells.${system}.hls
          ];
          packages = with pkgs; [
            neovim
            haskellPackages.hoogle
            ripgrep
            fd
            pkg-config
            lsof
            cachix
            watchexec
            fix-whitespace
          ];
        };
      in {
        devShells.default = developmentShell;
        devShells.ghcjs = developmentShell;

        # nix build                  -> result/{index.html,index.js}
        # nix build .#js             -> raw GHC JavaScript executable
        packages.default = website;
        packages.site = website;
        packages.js = jsExecutable;

        # nix run                    -> http://127.0.0.1:8080/
        # nix run .#serve            -> http://127.0.0.1:8080/
        # nix run .#watch            -> http://127.0.0.1:8080/        -> auto reloads on save
        apps.default = {
          type = "app";
          program = "${serve}/bin/exercise-tracker-serve";
          meta.description = "Serve Exercise Tracker locally";
        };
        apps.serve = self.apps.${system}.default;
        apps.watch = {
          type = "app";
          program = "${watch}/bin/exercise-tracker-watch";
        };

        # nix flake check            -> build and check generated assets
        checks.site = pkgs.runCommand "exercise-tracker-site-check" { } ''
          test -s "${website}/index.html"
          test -s "${website}/index.js"
          grep -q 'index.js' "${website}/index.html"
          mkdir -p "$out"
          touch "$out/passed"
        '';
      });
}
