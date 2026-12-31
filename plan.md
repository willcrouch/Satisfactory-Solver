# Satisfactory Linear Programming Factory Planner — Implementation Plan

## 1. Objective & Core Requirements
Build a decoupled web application for planning optimal Satisfactory 1.0+ production chains using Linear Programming (LP):

1. **Tier Selection:** Filter all unlocked buildings, recipes, and generators by selected Milestone Tier (`0–9`).
2. **Resource Constraints:** Allow a limit on impure, normal and pure nodes for each raw resource, or no limits when amounts are set. Water has no cap unless a number of Water Extractors is entered; otherwise it only costs their electricity.
   * **2a. Goals:** Set an amount per minute (e.g. 200 frames) using the least electricity or the least raw inputs, make as much as possible, or hold amounts and maximize the rest.
   * **2b. Most electricity:** From the nodes of one area, the most electricity left for the grid after the area's own machines are paid for.
3. **Alternate Recipes:** All alternate recipes count as available once their building and input items are reachable at or below the selected tier, except the ones the user unticks.
4. **Electricity Accounting:** Self-fund factory power (extractors + production buildings) using unlocked generators and available resources, plus optional fixed baseline grid power.
   * **4a. Configurable Power Slack:** Enforce a user-defined headroom buffer (default `5%`, i.e., `1.05x` total consumed MW).
5. **Text-Based Process Flow Mapping:** Render clean, image-free process maps showing exact item flows from raw extraction through intermediates to final output (e.g., `100/m Iron Ore -> 100/m Iron Ingot -> 100/m Iron Rod -> 500/m Screws`) using **Mermaid.js** (with raw `nodes`/`edges` JSON also returned for future Cytoscape.js upgrades).

---

## 2. System Architecture

GitHub Pages serves static files only, so the page solves the LP itself, in the visitor's browser. Nothing is hosted and there is no public API to protect.

* **Page (`docs/` on GitHub Pages):** `index.html`, `app.js` and `styles.css`, with `solver.js` (the LP) and `game_data.json`. The solver is HiGHS compiled to WebAssembly, kept in `docs/vendor/`. Mermaid.js comes from a CDN, pinned to one version with an integrity hash.
* **R (`api/`):** the parser that builds the game data, the same LP through `ROI` + `ROI.plugin.highs`, and a `plumber` API for use on your own PC. `api/tests/compare_page.R` checks that the page and R give the same answers; run it after changing either solver.

### Proposed Repository Layout
```text
Satisfactory-Solver/
├── plan.md
├── api/
│   ├── data/
│   │   ├── en-US.json           # Git-ignored official game dump (CommunityResources/Docs/)
│   │   ├── build_game_data.R    # Parser -> game_data.rds and docs/game_data.json
│   │   └── game_data.rds        # Normalized recipes, IO, extractors, generators, item tiers
│   ├── R/solver.R               # ROI LP builder, waste/power constraints, Mermaid graph builder
│   ├── plumber.R                # /health, /metadata, /solve
│   ├── run_local.R              # Page and API on your own PC
│   └── tests/                   # smoke_tests.R, compare_page.R
└── docs/                        # Served via GitHub Pages (main, /docs)
    ├── index.html, app.js, styles.css
    ├── solver.js                # The LP in the browser
    ├── game_data.json
    └── vendor/highs-1.16.1/
```

---

## 3. Phase 1 — Game Data Pipeline (`api/data/build_game_data.R`)

### Source Data
Parse Satisfactory 1.0+'s official `CommunityResources/Docs/en-US.json` into `api/data/game_data.rds` rather than hand-coding recipes.

### Required Parsing Rules
1. **UTF-16LE BOM Handling:** Detect leading `0xFF 0xFE` bytes and convert from `UTF-16LE` to `UTF-8` via `iconv()` before calling `jsonlite::fromJSON()`.
2. **Fluid/Gas Unit Scaling:** Items with `mForm` in `c("RF_LIQUID", "RF_GAS")` store quantities in $\text{cm}^3$; divide amounts by `1000` to convert to $\text{m}^3/\text{min}$.
3. **Building Whitelist:** Include only automated production buildings (`Smelter`, `Constructor`, `Assembler`, `Foundry`, `Refinery`, `Packager`, `Manufacturer`, `Blender`, `Particle Accelerator`, `Converter`, `Quantum Encoder`). Exclude Craft Bench, Build Gun, Equipment Workshop, and seasonal FICSMAS/event recipes.
4. **Variable Power Buildings:** For the Particle Accelerator, Converter and Quantum Encoder only (ordinary recipes also carry a factor of 1, which the game ignores), compute and store both:
   * `power_mw = mVariablePowerConsumptionConstant + 0.5 * mVariablePowerConsumptionFactor` (average)
   * `power_mw_peak = mVariablePowerConsumptionConstant + mVariablePowerConsumptionFactor` (peak)
   * Note: Coffee Stain's JSON key for cycle time is spelled `mManufactoringDuration` (with an `o`).
5. **Raw Resource Extraction Table (13 Resources):** Append synthetic extraction recipes (`is_extraction = TRUE`, zero inputs), one per kind of node, so that one machine is one node and extractor power is automatically budgeted. Ore, oil and nitrogen run at 250% clock speed, where a machine draws `2.5^1.321929` times its normal power:

   | Extractor | Impure / normal / pure per min | MW each |
   |---|---|---|
   | Miner Mk.3 (counted on at every tier) | 300 / 600 / 1200 | 151.1 |
   | Oil Extractor | 150 / 300 / 600 | 134.3 |
   | Resource Well Extractor (Nitrogen Gas, and Crude Oil wells from T8) | 75 / 150 / 300 | nitrogen 18.9 / 37.8 / 75.5, oil 42.0 / 83.9 / 167.9: the map's pressurizers (503.7 MW each) spread over what their wells give |
   | Water Extractor (100%) | 120 | 20 |

   * Resources unlock at: Iron Ore, Copper Ore, Limestone (T0), Caterium Ore, Raw Quartz, SAM (T1), Coal, Sulfur, Water (T3), Crude Oil (T5), Bauxite (T7), Uranium, Nitrogen Gas (T8).
6. **Generator Profiles (Satisfactory 1.0+ Rates):**
   * **Coal Generator (75 MW, 45/m Water):** Coal (15/m, T3), Compacted Coal (50/7/m, T3), Petroleum Coke (25/m, T5).
   * **Fuel Generator (250 MW):** Fuel (20/m, T5), Turbofuel (7.5/m, T5), Rocket Fuel (25/6/m, T8), Ionized Fuel (3/m, T9).
   * **Nuclear Power Plant (2500 MW, 240/m Water):** Uranium Fuel Rod (0.2/m -> +10/m Uranium Waste, T8), Plutonium Fuel Rod (0.1/m -> +1/m Plutonium Waste, T8), Ficsonium Fuel Rod (1/m -> 0 waste, T9).
   * **Geothermal Generator (one per geyser, no fuel):** 100 / 200 / 400 MW on average for an impure / normal / pure geyser, swinging from half to one and a half times that (`power_mw_low` is the half). MAM research that costs Motors, so T4 at the earliest. Only counted when geysers are given.
7. **Fixed-Point Tier Propagation:** Alternate and MAM recipes lack direct milestone tiers in `FGSchematic`. Seed raw extracted resources with their unlock tiers, then iteratively relax:
   * Generators take part in this step, because nuclear waste is made only by them.
   * $\text{tier}(\text{item}) = \min_{r \text{ producing item}} \max(\text{base\_tier}(r), \max_{k \in \text{inputs}(r)} \text{tier}(k))$
   * Stamp each recipe with its effective reachable tier and drop unreachable items (e.g., leaves, alien remains).

### Output Schema (`game_data.rds`)
A named list containing:
* `recipes`: `recipe_id, name, building, tier_unlocked, is_alternate, is_extraction, power_mw, power_mw_peak`
* `recipe_io`: `recipe_id, item, rate_per_min` (negative = input, positive = output)
* `generators`: `gen_id, name, tier_unlocked, power_mw, power_mw_low, node` (the last only for geysers)
* `generator_io`: `gen_id, item, rate_per_min` (negative = fuel/water, positive = nuclear waste)
* `item_tiers`: `item, tier` (all producible items with minimum unlock tier)
* `raw_resources`: character vector of the 13 raw resource display names

---

## 4. Phase 2 — LP Formulation & Graph Builder (`api/R/solver.R`)

### Dependencies
`ROI`, `ROI.plugin.highs` (fallback: `ROI.plugin.glpk`), `dplyr`, `tidyr`, `jsonlite`, `stringr`.
*(HiGHS is preferred over GLPK for numerical stability across wide Satisfactory scales like 0.5 Nuclear Pasta/min vs. 1,200 Water/min.)*

### Mathematical Model (Continuous LP)
Filter `recipes` and `generators` to `tier_unlocked <= tier`. Swap `power_mw` for `power_mw_peak` (and geothermal for its lowest output) if `use_peak_power == TRUE`.

* **Decision Variables** (all $\ge 0$):
  * $x_r$: Clock-adjusted machine count for recipe $r$ (fractional values = underclocking).
  * $g_p$: Generator count for fuel profile $p$. For geothermal, at most the number of geysers of that kind.
  * $y_i$: Net final output / AWESOME Sink surplus of item $i$ per minute.
* **Objective** (one of four; the first three also get the tie-breaker $- 10^{-6} \left(\sum_{r} \text{MW}_r x_r + \sum_{p} \text{MW}_p g_p\right)$):
  * As much as possible: $\max \sum_{i} w_i y_i$, where $w_i$ are user weights. With several items this tends to put everything into one; set amounts for a mix.
  * Least electricity: $\min \sum_{r} \text{MW}_r x_r$
  * Least raw inputs: $\min$ of total raw resources extracted per minute, every resource counting the same and Water not counted.
  * Most electricity: $\max \sum_{p} \text{MW}_p g_p - \sum_{r} \text{MW}_r x_r$, with no items asked for, no slack and no baseline power.

  The $-10^{-6} \cdot \text{MW}$ tie-breaker eliminates idle machines or wasted power on degenerate optima.
* **Constraints:**
  1. **Mass Balance (per item $i$):**
     $$\sum_r \text{IO}_{i,r} x_r + \sum_p \text{GenIO}_{i,p} g_p - y_i = 0$$
  2. **Nodes (per raw resource $m$ and kind of node $k$):**
     $$x_{m,k} \le \text{Nodes}_{m,k}$$
     *(A resource left out has no nodes, so the LP cannot invent unbounded ore. Water is a number of extractors, with no limit unless one is given. With set amounts and no resources given at all, nothing is limited, normal nodes are counted on, and the answer is what the factory needs.)*
  3. **Electricity Balance with Slack ($\alpha$):**
     $$\sum_p \text{MW}_p g_p - (1 + \alpha) \sum_r \text{MW}_r x_r \ge -\text{BasePower}$$
  4. **Radioactive Waste Protection:**
     If `allow_waste_storage == FALSE`, set upper bound $y_i \le 0$ (or the amount asked for) for everything the AWESOME Sink refuses: `Uranium Waste` and all it turns into (`Non-Fissile Uranium`, `Plutonium Pellet`, `Encased Plutonium Cell`, `Plutonium Waste`, `Ficsonium`, `Ficsonium Fuel Rod`), except Plutonium Fuel Rods. This forces Nuclear setups to reprocess/sink Plutonium Fuel Rods (T8) or close the Ficsonium loop (T9).
  5. **Target Amounts:** $y_i \ge \text{Amount}_i$ for every item with a set amount. If that cannot be met, a second solve finds the largest share of the targets that fits, and the API reports it.

### Process Map Builder (`build_process_graph()`)
1. Keep active recipes ($x_r > 10^{-4}$), active generators ($g_p > 10^{-4}$), and active net outputs ($y_i > 10^{-4}$).
2. Create node records and Mermaid declarations:
   * Recipes: `R_<id>["<Name><br/><machines>x <Building> (<MW> MW)"]`
   * Generators: `G_<id>(["<Name><br/><machines>x (+<MW> MW)"])`
   * Outputs: `OUT_<id>[["Output: <Item><br/><rate>/min"]]`
3. For each active item, allocate producer flows proportionally across consumers (`recipe inputs + generator inputs + net outputs`) and emit:
   * Edge objects: `{ from, to, item, rate }`
   * Mermaid edges: `SRC -->|"100.0/m Iron Ingot"| DST`
4. **Electricity Path:** Generators are solid green, and every node and arrow whose flow ends up in a generator is outlined green. Nodes and edges carry `power: true` for the same.
5. **Enhancement for Large Graphs:** If an item has $\ge 3$ active producers AND $\ge 3$ active consumers, optionally route it through a lightweight virtual pool node (`POOL_<item>`) to reduce visual edge crossings.

---

## 5. Phase 3 — Plumber API Contract (`api/plumber.R`)

*The page does not call this API. It is for use on your own PC.*

Load `GAME_DATA <- readRDS("data/game_data.rds")` once at startup. A `@filter cors` allows `GET, POST, OPTIONS` and the `Content-Type` header, for the GitHub Pages origin only (`CORS_ORIGIN` overrides it).

The API has no login, so it treats every caller as a stranger: requests over 20 KB are refused, every field is checked (a bad one gets a 400 with a readable message), a solve stops after 5 seconds, and the docs page is off. If it is ever hosted it must also sit on `127.0.0.1` behind an HTTPS proxy with a per-visitor request limit, under its own user with no access to other data on the machine.

### Endpoints

#### `GET /health`
Returns `{ "status": "ok", "recipes_loaded": 296 }`.

#### `GET /metadata`
Returns raw resource names and producible items with minimum unlock tier so the frontend dynamically filters dropdowns when the Tier changes:
```json
{
  "raw_resources": ["Iron Ore", "Copper Ore", "..."],
  "items": [{ "item": "Iron Ingot", "tier": 0 }, { "item": "Heavy Modular Frame", "tier": 5 }],
  "recipe_count": 296,
  "alt_count": 109
}
```

#### `POST /solve`
**Request Payload:**
```json
{
  "tier": 6,
  "resources": {
    "Iron Ore": [0, 2, 0],
    "Copper Ore": [1, 0, 0],
    "Limestone": [0, 1, 0],
    "Coal": [0, 1, 0],
    "Crude Oil": [0, 1, 0],
    "Water": 15
  },
  "targets": {
    "Heavy Modular Frame": 20
  },
  "minimize": "power",
  "power_slack": 0.05,
  "base_power": 0,
  "allow_waste_storage": false,
  "use_peak_power": false
}
```

`resources` are nodes: `[impure, normal, pure]`, for Crude Oil optionally followed by three counts for wells, and a number of extractors for Water. `targets` are amounts per minute. `minimize` is `"power"` or `"inputs"`. To make as much as possible, send `"maximize": { "Motor": 1 }` (item: weight) instead of `minimize`, alone or with `targets`; it needs `resources`. For the most electricity, send `"max_power": true` with `resources` and none of those three; `headroom_mw` is then what is left for the grid (send `"power_slack": 0`). `"locked_recipes"` lists the ids of alternates not unlocked yet. `"geysers": [impure, normal, pure]` adds geothermal power. A target that does not fit returns `status: "infeasible"` with a `message` and `share_possible`.

**Response Payload (`@serializer unboxedJSON`):**
```json
{
  "status": "optimal",
  "power": {
    "consumed_mw": 412.5,
    "slack_pct": 5,
    "required_with_slack": 433.13,
    "generated_mw": 433.13,
    "base_power_mw": 0,
    "headroom_mw": 20.63
  },
  "inputs": [{ "item": "Iron Ore", "rate_per_min": 1200 }],
  "outputs": [{ "item": "Heavy Modular Frame", "rate_per_min": 14.25 }],
  "machines": [
    {
      "recipe_id": "Recipe_Alternate_EncasedIndustrialPipe_C",
      "name": "Encased Industrial Pipe (Alt)",
      "building": "Assembler",
      "is_alternate": true,
      "machines": 7.12,
      "mw_used": 106.88
    }
  ],
  "generators": [
    { "gen_id": "gen_fuel", "name": "Fuel Generator (Fuel)", "machines": 1.73, "mw_generated": 433.13 }
  ],
  "nodes": [],
  "edges": [],
  "mermaid": "flowchart LR\n  ..."
}
```

---

## 6. Phase 4 — Static Frontend (`docs/` on GitHub Pages)

Build a clean, dependency-free single-page app (HTML + vanilla JS + Pico CSS/Tailwind CDN + Mermaid.js ESM CDN).

### UI Sections & Controls
1. **Status:** shows when the solver has loaded. Settings are kept in `localStorage`.
   * **Tabs:** "Make items" and "Max electricity". They share the tier and alternates, and each keeps its own nodes. Switching solves the tab you open. The electricity tab has no goals, headroom or baseline power, and its cards show what is left for the grid, generated, and used by the area.
2. **Tier & Solver Controls:**
   * Tier selector dropdown (`Tier 0` through `Tier 9`). Changing Tier greys out target items (with the tier they need) and raw resources not yet unlocked. A folded checklist turns single alternate recipes off.
   * **Power Slack (%)** numeric input (default `5`).
   * **Baseline Grid Power (MW)** numeric input (default `0`, for factories drawing from an existing global grid).
   * **Geothermal** checkbox (default off, on both tabs), which opens a row for impure, normal and pure geysers. The whole-map switch fills in 9 / 13 / 9.
   * Checkboxes: `Use Peak Variable Power` (default off), `Allow Radioactive Waste Storage` (default off).
3. **Target Outputs Builder:**
   * Dynamic list of rows: item, then "this many per minute" or "as many as possible", then the amount (or a weight when several items are maximized).
   * When nothing is maximized: use the least electricity, or the least raw inputs.
4. **Available Resources Panel:**
   * Each row shows its total per minute from the extraction table above. Water is a number of Water Extractors; blank means no limit.
   * "Use every node on the map" fills all rows with the map's own counts and gives the user's numbers back when switched off. Crude Oil has two rows, nodes and wells.
   * A "limit what I can use" switch, then one row per resource with the number of impure, normal and pure nodes, plus
5. **Results Dashboard:**
   * **Power KPI Cards:** Consumed MW, Required MW (with slack), Generated MW (incl. base), Net Headroom MW.
   * **Process Map Panel:** Renders `response.mermaid` using `mermaid.render()` inside a scrollable/zoomable SVG container, plus a `"Copy Mermaid"` button and `"Toggle Raw Text Flow"` view (plain-text edge list for fast reading).
   * **Machines & Generators Tables:** Sortable tables showing recipe name (with an `ALT` badge for alternates), building type, exact machine count, rounded-up building count (`Math.ceil`), and MW draw.

---

## 7. Phase 5 — Verification & Deployment Checklist

### Backend Smoke Tests
1. Run `Rscript api/data/build_game_data.R` and verify 296 recipes (109 alternates) load cleanly into `api/data/game_data.rds`.
2. Start `plumber.R` and verify:
   * `GET /health` returns `status: "ok"`.
   * `GET /metadata` returns 13 raw resources and tier-sorted items.
   * **Test A (Tier 3 Cast Screw + Coal):** 120 Iron, 30 Coal -> maximizes Reinforced Iron Plates (14.55/min through `Stitched Iron Plate (Alt)`, better than 11.19/min through `Cast Screws (Alt)`), self-funds Coal Generators + Water Extractors with 5% headroom.
   * **Test B (Tier 6 HMF + Oil):** Verifies multi-output Oil byproducts (`Heavy Oil Residue`, `Polymer Resin`) sink cleanly without infeasibility and fuel generators power the factory.
   * **Test C (Tier 8 Nuclear Waste Guard):** With `allow_waste_storage: false`, confirms nothing the AWESOME Sink refuses is left over.
   * **Most electricity:** one normal Coal node at Tier 3 leaves 2,548.9 MW (40 generators, less a miner and 15 Water Extractors); one normal Crude Oil node at Tier 5 without alternates leaves 2,215.7 MW.
   * Tests A–C and the goals run with `Rscript api/tests/smoke_tests.R`.

### Deployment
1. After a game update: copy in the new `en-US.json`, run `Rscript api/data/build_game_data.R`, then the two test scripts.
2. After any change in `docs/`: `node api/stamp_page.cjs`. It tags the page's files with a version, so browsers never mix old and new ones, and an open page can say when a newer one is out.
3. Push to `main`. GitHub Pages serves `/docs` from it.
