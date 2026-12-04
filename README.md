# Exercise Tracker

Exercise Tracker is a Haskell web application for planning exercise sessions and, eventually, recording workouts and tracking progression.

The application also serves as a practical environment for exploring an approach to web development in Haskell. The aim is to make use of Haskell's type system and functional programming techniques where they improve correctness, readability and maintainability, without making ordinary application development unnecessarily complicated.

Rather than designing an entire web framework upfront, reusable abstractions are being developed as the application presents a need for them.

## Current development

Development is currently focused on the frontend, using [Miso](https://github.com/dmjio/miso) and GHC's JavaScript backend.

The session planner currently supports:

- Editing exercise names, sets, repetitions and intensity.
- Maintaining a working copy of a session separately from its saved state.
- Detecting unsaved changes, saving and cancelling edits.
- Removing entirely empty exercise records when normalising a session.

All application state is currently held in memory. Saving a session does not persist it across browser reloads. Sets, repetitions and intensity currently use basic integer parsing; more comprehensive validation, repetition ranges, decimal weights and weight units are planned. The session viewer is still a placeholder.

## Frontend architecture

The frontend follows Miso's model, view and update architecture. The application model and its state transitions are written in pure Haskell, with Miso handling browser events and rendering.

The code is divided between application-specific functionality and reusable HTML and CSS abstractions.

- `Model.hs` contains the application state, actions and pure state transitions.
- `Main.hs` defines the application views and connects them to the model.
- `General.*` contains application-specific elements, CSS classes, themes and styles.
- `Library.*` contains reusable abstractions over Miso's HTML elements, attributes and CSS.

### Typeclasses

Typeclasses are used where we want to define common behaviour across different types without tying the implementation to a particular application.

For example, the `CssClass` typeclass allows an application to define its own CSS classes as Haskell data types rather than using raw strings throughout its views:

```haskell
class CssClass a where
  className :: a -> MisoString
```

An application can then provide its own instance of `CssClass`. The reusable element construction functions only need to know that the supplied type implements the typeclass:

```haskell
elClass
  :: CssClass css
  => Tag tag
  -> css
  -> [View context props model action]
  -> View context props model action
```

The same CSS class type can be used when constructing elements and defining CSS selectors. This reduces the possibility of mismatched class names between HTML and CSS, whilst allowing each application to define its own classes.

### GADTs and typed HTML attributes

Generalised Algebraic Data Types (GADTs), together with `DataKinds`, are used to represent HTML tags. A simplified example of the tag definitions is:

```haskell
data TagName = InputTag | DivTag

data Tag (tag :: TagName) where
  INPUT :: Tag 'InputTag
  DIV   :: Tag 'DivTag
```

Unlike an ordinary enumeration of HTML tags, each constructor carries a different type-level tag. This allows us to associate attributes with particular kinds of HTML element.

The element construction function requires the tag and its attributes to agree on that type:

```haskell
elAttr
  :: Tag tag
  -> [Attribute tag model action]
  -> [View context props model action]
  -> View context props model action
```

For example, the `size` attribute is defined specifically for input elements:

```haskell
type InputAttribute model action =
  Attribute 'InputTag model action

size :: Int -> InputAttribute model action
```

Consequently, the following is valid:

```haskell
elAttr INPUT [size 5] []
```

Whereas the following is rejected at compile time:

```haskell
elAttr DIV [size 5] []
```

The intention is to catch incompatible combinations of HTML elements and attributes during compilation, rather than discovering them in the browser. Attributes that are shared between different kinds of element can also be expressed through typeclasses, as with the `CanDisable` constraint used for form controls.

The library does not attempt to encode the entire HTML specification in the type system. It provides guarantees for the elements and attributes it currently models, with an explicit escape hatch for cases that are not yet covered.

### Reusable library

The `Library.*` modules currently live within the frontend package so that they can evolve alongside a real application.

As development progresses and the interfaces become more established, the intention is to extract the reusable functionality into a standalone Haskell library. Exercise Tracker will then become one of the applications using that library.

## Backend and common packages

The repository contains separate frontend, backend and common Cabal packages. The backend and common packages are currently scaffolding; their implementation has not yet started.

Some ideas for their future development include:

- Using ordinary `IO` for backend operations, with explicit dependencies and straightforward control flow rather than introducing a large monad transformer stack by default.
- Using `STM` where concurrent processes genuinely require coordination, rather than using it for all application state.
- Exploring practical approaches to concurrent requests, batching and caching when the application presents a need for them.
- Keeping application logic independent of a particular database or infrastructure provider. PostgreSQL may be used in production, whilst alternatives such as SQLite could be supported locally where appropriate.
- Keeping logging and other shared services explicit, potentially introducing request-scoped service records as the backend grows.
- Establishing authentication, authorisation and server-side validation independently of the frontend.
- Using the common package for shared API contracts, request and response types, and domain types or pure validation logic where sharing is appropriate.

These are development directions, not implemented features or final architectural decisions.

## Project structure

```text
exercise-tracker/
├── frontend/
│   ├── app/Main.hs
│   ├── src/
│   │   ├── Model.hs
│   │   ├── General/
│   │   └── Library/
│   ├── static/index.html
│   └── exercise-tracker.cabal
├── backend/
│   ├── app/Main.hs
│   └── exercise-tracker-backend.cabal
├── common/
│   ├── src/Common/API.hs
│   └── exercise-tracker-common.cabal
├── cabal.project
├── flake.nix
├── flake.lock
├── hie.yaml
└── .envrc
```

## Development environment

The project uses Nix flakes to provide a reproducible development environment and build the frontend. The flake currently targets `x86_64-linux`.

The development shell includes GHC's JavaScript toolchain, native Haskell tooling for editor support, Cabal, HLS, Neovim and other development utilities. Dependencies used by the Nix build are pinned through `flake.lock`.

Nix must have the `nix-command` and `flakes` experimental features enabled. With direnv configured, run the following from the repository root:

```sh
direnv allow
```

Alternatively, enter the development shell manually:

```sh
nix develop
```

The flake configures the Miso Cachix binary cache to help reduce build times. Accepting its substituter and public key is a supply-chain trust decision.

### Building and running

Build the frontend:

```sh
nix build
```

The resulting website is available through `result/`, containing the HTML and compiled JavaScript.

Run the local development server:

```sh
nix run .#serve
```

Open <http://127.0.0.1:8080/> in a browser. The server binds to the local loopback interface.

To rebuild and restart the server when relevant source files change:

```sh
nix run .#watch
```

Refresh the browser after a rebuild to load the updated application.

Other useful commands:

```sh
nix build .#js       # Build the JavaScript executable directly
nix flake check      # Check the generated website assets
fix-whitespace       # Remove trailing whitespace from changed source files
```

The `fix-whitespace` utility uses `trailing-whitespace-fixer` on changed Haskell, Nix and Cabal files. It may return a non-zero exit status when it makes corrections. Review the resulting diff before staging changes.

New source files need to be added to Git before they are visible to a normal Git-based Nix flake build. HLS provides useful editor feedback, but it does not replace building and testing the JavaScript application in a browser.

## Development roadmap

The immediate goal is to complete the single-session planner before expanding the application:

1. Add numeric validation and appropriate error messages.
2. Support decimal weights and kilogram/pound selection.
3. Support repetition ranges and subsequently more complex repetition structures.
4. Implement the session viewer and allow completed workout results to be recorded in memory.
5. Extend the training model as required, including multiple sessions, progression and different training methods.
6. Develop the backend and common packages, including persistent storage and authentication.

The reusable library will continue to develop alongside the application. Its extraction into a separate package will be considered once there is sufficient practical experience with its interfaces.
