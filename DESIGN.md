# SpaceKing — Game Design & Technical Architecture

> **High Concept:** A punchy, 20–35 minute turn-based Sci-Fi 4X on a hex-tiled galaxy where rich sectors run dry, depleted worlds are repurposed into logistics hubs and fortresses, and empires race to seize and hold the **Galactic Core Ring** to claim the crown.

---

## 1. Core Pillars

1. **Anti-Turtle Economy (Finite Deposits):** Every resource-bearing hex has a finite pool. Turtling leads to starvation; survival demands constant outward expansion toward the richer core.
2. **Repurpose, Don't Abandon:** When a sector's deposits are exhausted, you convert it into strategic infrastructure — **Supply Relays**, **Shipyards**, or **Fortresses** — turning your old industrial heartland into a war machine.
3. **Logistics-Driven Warfare:** Stackable fleets with clean auto-resolved combat, constrained by **Supply Range** from your outposts and relays. Cutting an enemy's relay line cripples their advance.
4. **King of the Hill Climax:** Victory isn't a 3-hour mop-up. Capturing and holding the **Central Throne + 3 adjacent Core sectors for 5 consecutive turns** triggers an all-AI coalition rush and decides the match in a dramatic multi-front siege.
5. **Crisp Tactical Sci-Fi Presentation:** High-contrast dark space, glowing hex borders, geometric icons, and clean telemetry (*Slipways* / *FTL* clarity) running identically in the browser (WebAssembly) and on native desktop.

---

## 2. Game Rules & Systems

### 2.1 Galaxy Map & Hex Sectors
- **Coordinate System:** Axial hex coordinates `(q, r)` with cube-coordinate distance and pathfinding.
- **Map Sizes (Configurable):**
  - **Small:** Radius 5 (~91 hexes), 3 empires, 15–20 min.
  - **Medium (Default):** Radius 6 (~127 hexes), 4 empires, 20–35 min.
  - **Large:** Radius 7 (~169 hexes), 6 empires, 35–50 min.
- **Sector Types:**
  - **Throne Sector `(0, 0)`:** The Galactic Core. Rich in Core Crystals; fortified by ancient automated guardians at match start.
  - **Core Ring (Distance 1 from center — 6 hexes):** High-yield sectors containing **Core Crystals** and heavy Metal/Energy deposits.
  - **Star System:** Balanced Metal + Research deposits; ideal for Outposts and later Shipyards.
  - **Asteroid Belt:** Heavy Metal deposit; slight movement/defense modifier.
  - **Nebula:** Rich Energy/Fuel deposit; blocks long-range sensors and grants defensive cover.
  - **Deep Void:** No resources, cheap transit space; prime location for **Supply Relays** or **Fortresses**.
  - **Anomaly:** Unexplored marker under fog of war (derelict fleet, pirate nest, ancient warp gate, or hidden rich deposit).

### 2.2 Resources & Depletion
Four resources total — three core, one rare strategic:
- **Metal:** Builds ships and sector structures.
- **Fuel / Energy:** Pays fleet movement/upkeep and powers Supply Relays & Fortresses.
- **Research:** Unlocks nodes in the compact tech tree.
- **Core Crystals (Rare):** Found primarily in the Core Ring and rare anomalies; builds Dreadnoughts, top-tier tech, and strengthens Core defenses.

**Depletion Loop:**
- Each colonizable sector starts with finite deposit reserves (e.g., `Metal: 120`, `Fuel: 80`, `Research: 60`).
- Building an **Extractor / Outpost** harvests a fixed rate per turn (e.g., `+15 Metal/turn`) until the deposit hits `0`.
- **Depleted State:** Once all deposits in a hex reach `0`, the tile visually shifts to a stripped/exhausted state and stops producing raw yields. The player can then **repurpose** the sector at reduced cost into:
  - **Supply Relay:** Extends fleet Supply Range by `+3 hexes` from this sector.
  - **Shipyard:** Builds and reinforces fleets directly near the front.
  - **Fortress:** Grants `+50%` fleet defense bonus and blocks enemy pass-through (Zone of Control).

### 2.3 Fleets, Supply Range & Auto-Resolved Combat
- **Stackable Fleets:** A fleet is a single token on a hex containing any mix of 5 distinct ship roles:
  1. **Scout:** High movement (3 hexes/turn), extended vision radius, triggers anomalies safely.
  2. **Harvester:** Establishes Outposts on unclaimed sectors and boosts extraction rate.
  3. **Frigate:** Fast, cheap skirmisher; bonus vs Scouts/Harvesters and screens larger ships.
  4. **Cruiser:** Balanced frontline workhorse; strong vs Frigates, efficient Fuel upkeep.
  5. **Dreadnought:** Heavy capital ship (costs Metal + Core Crystals); excels at breaking Fortresses and Throne guardians.
- **Supply Range:** Every fleet must stay within **Supply Range** (default 3 hexes from any owned Outpost or Supply Relay). Out-of-supply fleets suffer `-30%` combat power and cannot repair.
- **Auto-Resolved Combat:** Moving into an enemy-occupied hex previews expected odds and resolves cleanly using:
  - Ship role counters (Frigate > Scout, Cruiser > Frigate, Dreadnought > Cruiser/Fortress).
  - Terrain & Fortress modifiers (Nebula cover, Fortress `+50%`, Out-of-Supply `-30%`).
  - Concise post-battle telemetry log (losses per ship class).

### 2.4 Asymmetric Factions (Planned Roster)
1. **Terran Directorate (Balanced Industrialists):** Faster Extractor output (`+20%` harvest speed) and cheaper repurposing into Shipyards.
2. **Vespera Nomads (Logistics & Mobility):** `+1` base Supply Range and mobile Harvesters that siphon resources without permanent Outposts.
3. **Aether Syndicate (Tech & Anomalies):** Start with bonus Research, reveal anomalies at greater range, and unlock top-tier techs faster.
4. **Iron Hegemony (Fortress & Dreadnoughts):** Stronger Fortresses (`+75%` defense) and discounted Cruiser/Dreadnought Metal costs.

### 2.5 Compact Tech Tree (12–18 Nodes, 3 Branches)
- **Extraction:** Deep Core Mining (+yield efficiency), Rapid Repurposing (-cost), Crystal Refining.
- **Expansion:** Subspace Relays (+1 Supply Range), Long-Range Sensors (+1 vision), Warp Gates (instant transit between linked Relays).
- **Military:** Frigate Swarm Doctrine, Cruiser Hull Plating, Dreadnought Chassis, Siege Bombardment (ignores half of Fortress bonus).

### 2.6 Win Condition — Crown of the Space King
- Control the **Central Throne `(0, 0)`** AND at least **3 of the 6 Core Ring sectors** simultaneously.
- Holding this starts a **5-turn Coronation Countdown** visible to all empires.
- All surviving AI empires immediately enter **Coalition Rush** mode, prioritizing attacks on the claimant's Core sectors and Supply Relays.
- Survive 5 turns → **Victory (Space King)**. Losing the Throne or dropping below 3 Core Ring sectors resets the countdown.

### 2.7 Difficulty Tiers & Coronation (Current Build)
- **Cadet:** forgiving rival stats, richer deposits, weaker Core pickets, 3-turn Coronation. AI does not use active skills and rarely contests the Core.
- **Captain:** balanced rival stats, standard deposits, 5-turn Coronation. AI uses Nova Salvo / Nanite Repair and applies moderate Crown pressure.
- **Admiral:** 4 rivals with 3 AP, smarter AI using all active skills, scarcer deposits, tougher Core pickets, 5-turn Coronation with aggressive coalition rush.
- **Win Condition (implemented):** Defeat the Throne Guardian at `(0,0)`, spend 1 AP to begin the Coronation, then keep the flagship on the Throne for the full countdown. Leaving the Throne or losing the flagship cancels it. Rivals can also claim and hold the Throne.

---

## 3. Technical Architecture (Single-Codebase C++ for Web & Desktop)

### 3.1 Stack
- **Language:** C++20
- **Windowing, Input & Timing:** SDL2 (native via Homebrew/system SDL2, web via Emscripten `-sUSE_SDL=2`)
- **Rendering:** OpenGL 3.3 Core (Desktop) / WebGL 2.0 / OpenGL ES 3.0 (Browser) — clean batched 2D/hex shader pipeline for glowing hexes, borders, starfields, and vector ship icons.
- **UI / HUD:** Dear ImGui (dockable/custom-styled tactical sci-fi theme) rendered with the same SDL2 + OpenGL3/WebGL2 backend on both native and browser.
- **Build Systems:**
  - `CMakeLists.txt` for cross-platform native + `emcmake cmake` WASM builds.
  - `Makefile` for zero-friction macOS native builds (`make native`) and Emscripten web builds (`make wasm`).

### 3.2 Module Layout
```text
SpaceKing/
├── DESIGN.md              # This document
├── CMakeLists.txt         # Native + Emscripten CMake build
├── Makefile               # Quick local build targets (native / wasm)
├── web/
│   └── shell.html         # Minimal dark-themed Emscripten HTML shell
├── third_party/
│   └── imgui/             # Dear ImGui (docking/master + SDL2 & OpenGL3 backends)
└── src/
    ├── main.cpp           # Platform bootstrap (SDL2 + GL + main loop / emscripten_set_main_loop)
    ├── core/
    │   ├── hex.hpp        # Axial/cube hex math, neighbors, distance, pixel conversion
    │   ├── game_state.hpp # Sectors, deposits, fleets, empires, Core countdown
    │   └── game_state.cpp # Map generation, turn simulation, depletion, supply BFS, combat, AI
    └── render/
        ├── renderer.hpp   # Batched GLSL hex & vector icon renderer (GL 3.3 / WebGL2)
        └── renderer.cpp   # Camera pan/zoom, hex picking, glowing borders, fleet badges
```

### 3.3 Vertical Slice Milestones
- **Milestone 1 (Current Scaffold):** Interactive hex galaxy (radius 6, 127 hexes), pan/zoom camera, fog of war, finite resource deposits that visibly deplete each turn, repurposing depleted hexes into Relays/Shipyards/Fortresses, stackable fleets with Supply Range highlighting, basic auto-resolved combat, 3 AI opponents, and the 5-turn Core Ring victory countdown — all running natively and ready for Emscripten WASM.
- **Milestone 2:** Tech tree UI, asymmetric faction selection, anomaly event popups, and richer AI coalition behavior.
- **Milestone 3:** Save/load serialization, sound effects (WebAudio/SDL2_mixer), and visual polish (particles, animated fleet movement, shader bloom).
