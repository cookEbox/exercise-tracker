# Exercise Tracker - step 1

First iteration: a local counter built with Haskell + Miso and compiled by the GHC JavaScript backend. There is **no backend, login, database, or deployment in this iteration**.

The flake dev shell and `flake.lock` pin the Miso toolchain (using the upstream Miso sampler lock at the time this starter was authored). The `cabal.project` pins the Miso application library to tag `1.15.0`.

## Prerequisites

Nix installed, with `nix-command` and `flakes` enabled; internet access to retrieve Nix inputs, Haskell sources and the SWC command used by the upstream sampler.

## Run

```bash
cd exercise-tracker-step1
nix develop
make init
make js
make serve
```

Open <http://127.0.0.1:8080/>. Press +/- and Reset.

`make serve` binds to loopback only: this is a local prototype, not a publicly exposed service.

**Important:** The current upstream Miso JS sampler uses `bunx --bun swc` as its final bundling step. This invokes the external SWC package and is not yet hermetically pinned; we should pin that dependency (or replace it with a Nix-provided builder) before using this project for CI or client production.

## Design

- `src/Counter.hs`: ordinary records and pure transition function; no Miso dependency.
- `app/Main.hs`: thin Miso adapter, HTML and Haskell-defined CSS.
- `flake.nix` + `flake.lock`: pinned JS compiler development shell.
- `Makefile`: build JS and serve locally.

## Success criteria

- `nix develop` enters the JS development shell.
- `make init && make js` builds a browser JavaScript bundle under `public/`.
- `make serve` serves `127.0.0.1:8080`.
- +/- and Reset update the count without refreshing.
- `src/Counter.hs` has no dependency on the UI framework.

## Deliberately postponed

1. Provider / NixOS / CI-CD research and decisions.
2. Login, sessions, credentials and authorisation.
3. Exercise programme and progress model, database, pages and forms.
4. Staging and production deployment.

## Verification status

The source has been prepared using the current upstream Miso API and sampler files, but it has **not been built or executed here**: this execution environment does not provide Nix or GHC and has no outbound DNS. If the first local build fails, use the exact compiler output to adjust this smallest slice before moving on.
