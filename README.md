# Exercise Tracker — Step 1: Miso counter

A small counter written in Haskell, compiled to browser JavaScript using **GHC's integrated JavaScript backend**, and hosted locally. The counter's state transitions are pure Haskell; Miso handles UI events and rendering.

This iteration has **no backend, database, login, SSR, or deployment**. Its purpose is to establish a working JavaScript-targeted Haskell application and a reusable Nix/Cabal workflow.

## Prerequisites

- Nix with the `nix-command` and `flakes` experimental features enabled.
- direnv with nix-direnv already enabled in your shell (as in the KVMswitch project).
- Linux x86_64 for this first flake, matching the KVMswitch development host.
- Trust the Miso Cachix substituter/public key when Nix prompts, if you choose to use its binary cache. This is a supply-chain trust decision.

## Development environment

`.envrc` consists of exactly:

```sh
use flake .
```

In the project directory, run once:

```sh
direnv allow
```

Moving into the directory will subsequently activate the default Nix development shell. It contains the Miso **GHC JavaScript** cross-compiler, matching native GHC/HLS for Neovim, Cabal, Hoogle, ghcid, ripgrep, fd, pkg-config, lsof, and Cachix.

Check the environment:

```sh
command -v javascript-unknown-ghcjs-ghc
command -v haskell-language-server-wrapper
command -v nvim
```

You can test the same shell without direnv using `nix develop`.

## Build and run (no Makefile)

From the repository root:

```sh
nix build
nix run .#serve
```

Open **http://127.0.0.1:8080/** and test increment, decrement, and reset.

`nix build` produces a `result` symlink to an immutable Nix store directory containing:

```text
result/
  index.html
  index.js
```

`nix run .#serve` builds that same result if needed, then runs `http-server` bound to the loopback address. Stop it with Ctrl-C. The site is not exposed externally.

Other commands:

```sh
nix build .#js       # raw compiled Haskell JS output (.jsexe)
nix build .#site     # same website as 'nix build'
nix flake check      # build/check non-empty HTML and JS assets
nix develop          # manual alternative to direnv
```

**Important:** The first `nix build` may take time while fetching or compiling the pinned GHC JS toolchain and dependencies. The Miso Cachix can reduce that cost. Subsequent builds reuse Nix's cache, but rebuilding with Nix for every source edit is less incremental than `cabal build`; we can introduce a fast local watch/dev loop after this basic setup works.

## Haskell / Nix responsibilities

| File | Role |
| --- | --- |
| `src/Counter.hs` | Plain records, actions and pure `step` transition |
| `app/Main.hs` | Miso adapter, counter view and CSS in Haskell |
| `exercise-tracker.cabal` | Haskell executable and dependencies |
| `cabal.project` | Optional direct Cabal development, pinned to the same Miso commit |
| `flake.nix` and `flake.lock` | Pinned compiler, Nix package build, local server and checks |
| `.envrc` | Loads `devShells.default` through direnv |
| `static/index.html` | HTML shell; loads the generated JS |

The flake's `packages.default` uses Miso's **cross-compiled Haskell package set** and `callCabal2nix` to build the Cabal executable. This is an offline, Nix-managed build: it does **not** run `cabal update` or download source packages during the build. `cabal.project` is for direct Cabal work; Nix resolves the Miso dependency from its pinned package set instead.

To package the website, Nix copies the generated `exercise-tracker.jsexe/all.js` to `index.js` alongside the static files. We deliberately **do not minify** in Step 1. That removes the former `bunx swc` network dependency and keeps the build understandable. A pinned minifier can be introduced later if browser payload size is an issue.

The default shell includes a native HLS toolchain for editor integration, while browser builds use `javascript-unknown-ghcjs-ghc`. HLS checking cannot replace actually compiling/running the JavaScript target.

## Migrating from the previous starter

1. Replace `flake.nix` with the updated file, keeping your existing `flake.lock`.
2. Keep `.envrc` as `use flake .` — nothing else is required.
3. Update `cabal.project` to the pinned Miso revision in this project if using Cabal directly.
4. Remove the old `Makefile`; its compilation, asset copying and local serving jobs are now Nix outputs.
5. Run `direnv reload`, `nix build`, then `nix run .#serve`.

**If these files are new/untracked in a Git flake, `git add` them before building.** Nix flakes based on Git normally only see Git-tracked files. You do not need to commit every change before building; a dirty-tree warning is normal.

## Next milestones (not implemented)

1. Evaluate NixOS-capable VPS/VPC providers and a CI/CD approach.
2. Add authentication and user management.
3. Build exercise programmes, sessions and progress tracking.
4. Deploy and operate the application.

## Verification status

This is based on the pinned Miso 1.15.0.0 flake and nixpkgs GHC JavaScript package builder. The Nix build has **not** been executed here because Nix and GHC are unavailable in this environment. In particular, the assumed installed JS path (`bin/exercise-tracker.jsexe/all.js`) is based on nixpkgs' JS `jsexe` installation convention and should be verified by your first `nix build`. Do not treat the sample as production-verified until it compiles and the browser counter works.
