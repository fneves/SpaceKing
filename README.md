# SpaceKing

A turn-based sci-fi 4X / tactical flagship strategy game on a hex-tiled galaxy, written in **OCaml** and compiled to JavaScript via **js_of_ocaml** as a static Progressive Web App (PWA).

**Play live:** https://spaceking-6f085.web.app

## Screenshots

![SpaceKing Gameplay Map](docs/screenshots/gameplay.png)

*Hex galaxy map with sector inspection, fuel/hull/action telemetry, and nearby star systems, nebulae, and asteroid fields.*

![SpaceKing Flagship Evolution Tree](docs/screenshots/evolution-tree.png)

*Flagship Evolution Tree (`Propulsion`, `Systems`, and `Armament` branches) upgrading from the `Mk.I Vanguard Corvette` through `Mk.III`.*

## Gameplay Overview

- **Hex Galaxy Sizes:** Choose between **Quick** (91 sectors), **Standard** (127 sectors), or **Epic** (169 sectors).
- **Difficulty Tiers:** Choose **Cadet** (forgiving rivals, richer deposits, shorter Coronation), **Captain** (balanced), or **Admiral** (4 rivals, smarter AI using active skills, scarcer deposits, tougher Core).
- **Real-Time Ship Duels:** Rival flagship attacks and the Throne Guardian trigger a dedicated real-time battle scene with manual Light / charged turret shots, energy/stamina management, telegraphed enemy casts, Perfect Evade timing, and a 15-node evolution tree (9-node capacity, up to 5 equipped battle actives, paid respec).
- **Coronation Countdown:** Defeat the Throne Guardian, claim the Crown, then hold the Galactic Throne through a multi-turn Coronation while rival empires rush to stop you.
- **Finite Sector Deposits:** Star systems, asteroid belts, and nebulae hold finite Fuel, Metal (`M`), Research (`R`), and Core Crystal (`C`) reserves—pushing expansion toward the Galactic Core rather than turtling.
- **Flagship Progression:** Spend harvested resources to evolve your flagship across three 3-tier skill branches (`Propulsion`, `Systems`, `Armament`), unlocking passive bonuses and active cooldown abilities.
- **Galactic Core Objective:** Navigate toward `CORE`, battle rival empires, and seize the Galactic Core Ring.

## Tech Stack

- **Language & Compiler:** OCaml + `dune` (`>= 3.10`) + `js_of_ocaml` / `js_of_ocaml-ppx`
- **Frontend:** HTML5 `<canvas>` renderer, CSS glass HUD, and Service Worker PWA (`web/`)
- **Hosting:** Firebase Hosting (`dist/`)

## Project Structure

```text
SpaceKing/
├── dune-project          # Dune project metadata
├── Makefile              # Release build, local dev server, and clean targets
├── firebase.json         # Firebase Hosting config (serves dist/)
├── src/
│   ├── dune              # js_of_ocaml executable config
│   ├── hex.ml            # Axial/cube hex math and pathfinding
│   ├── game_state.ml     # Galaxy generation, turns, resources, combat, AI
│   ├── renderer.ml       # Canvas rendering and HUD integration
│   └── main.ml           # Entry point and event loop
└── web/                  # Static HTML, CSS, PWA manifest, icons, and sprite assets
```

## Build & Run Locally

### Prerequisites

- [opam](https://opam.ocaml.org/) with OCaml, `dune`, `js_of_ocaml`, and `js_of_ocaml-ppx` installed
- Python 3 (for the local static server)

### Commands

```bash
# Build release bundle into dist/
make build

# Build and serve locally at http://localhost:8080
make serve

# Remove _build/ and dist/
make clean
```

## Deploy

Deploys as pure static files from `dist/` to Firebase Hosting:

```bash
make build
npx firebase-tools deploy --only hosting
```

## License

[MIT](LICENSE)
