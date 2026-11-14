{
  description = "Exercise Tracker - Haskell/Miso JavaScript starter";

  nixConfig = {
    extra-substituters = [ "https://haskell-miso-cachix.cachix.org" ];
    extra-trusted-public-keys = [
      "haskell-miso-cachix.cachix.org-1:m8hN1cvFMJtYib4tj+06xkKt5ABMSGfe8W7s40x1kQ0="
    ];
  };

  inputs.miso.url = "github:dmjio/miso";

  outputs = { self, miso }:
    miso.inputs.flake-utils.lib.eachDefaultSystem (system: {
      devShells.default = miso.devShells.${system}.ghcjs;
      devShells.ghcjs = miso.devShells.${system}.ghcjs;
    });
}
