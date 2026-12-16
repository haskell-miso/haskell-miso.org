{
  description = "haskell-miso.org — the miso website, written in miso";

  inputs = {
    miso.url = "github:dmjio/miso";
    # The GitHub mirror of gitlab.haskell.org/haskell-wasm/ghc-wasm-meta, at
    # the same commit miso pins: CI runners time out on gitlab.haskell.org.
    miso.inputs.ghc-wasm-meta.url = "github:haskell-wasm/ghc-wasm-meta/358ea50b8496a69da6ce375c0c58bc049dbcb92d";
  };

  outputs = inputs:
    inputs.miso.inputs.flake-utils.lib.eachDefaultSystem (system: {
      # `nix develop`         → vanilla GHC 9.12 (prerenderer)
      # `nix develop .#wasm`  → GHC WASM backend (the site itself)
      # `nix develop .#ghcjs` → GHC JavaScript backend
      # `nix develop .#mhs`   → MicroHs (mhs) with miso installed, and emscripten
      devShell = inputs.miso.outputs.devShells.${system}.default;
      devShells.default = inputs.miso.outputs.devShells.${system}.default;
      devShells.wasm = inputs.miso.outputs.devShells.${system}.wasm;
      devShells.ghcjs = inputs.miso.outputs.devShells.${system}.ghcjs;
      devShells.mhs = inputs.miso.outputs.devShells.${system}.mhs;
    });
}
