"use strict";
// The same linear model as api/R/solver.R, solved in the browser with HiGHS.
// Change one and change the other: api/tests/compare_page.R checks they agree.
const SatisfactorySolver = (() => {
  // The AWESOME Sink refuses these: Uranium Waste and all it turns into, except Plutonium Fuel Rods
  const WASTE_ITEMS = ["Uranium Waste", "Non-Fissile Uranium", "Plutonium Pellet", "Encased Plutonium Cell",
    "Plutonium Waste", "Ficsonium", "Ficsonium Fuel Rod"];
  const FREE_INPUT = "Water";   // not counted as an input, and only capped when a cap is given
  const POWER = "Electricity";  // an output like any other, in MW: what the generators make less what the machines use
  const CANNOT_MAKE = { status: "infeasible", share_possible: 0, message: "None of this can be made with these resources, power and recipes" };
  const NO_POWER = { status: "infeasible", share_possible: 0, message: "These nodes cannot make more electricity than their own machines use" };
  const amountText = (item, x) => x.toFixed(1) + (item === POWER ? " MW" : "/min");
  const NODES = ["impure", "normal", "pure", "impure well", "normal well", "pure well"];   // oil has both
  const ACTIVE_TOL = 1e-4;      // anything smaller is solver noise
  const TIE_BREAKER = 1e-6;     // per MW: stops idle machines and wasted power on ties
  const MAX = 1e6;
  const POWER_EXPONENT = 1.321929;   // at half speed a machine draws 0.5 ^ this of its power

  const round = (x, digits) => Number(x.toFixed(digits));
  const sum = (list) => list.reduce((a, b) => a + b, 0);
  const terms = (pairs) => pairs.filter(([c]) => c !== 0)
    .map(([c, name]) => `${c < 0 ? "-" : "+"} ${Math.abs(c)} ${name}`).join("\n  ");

  // What there is at a tier: its recipes and flows, and the best belt and pipe. A machine moves each
  // item over one belt or pipe, so it gives no more than that line can carry. Miners and pumps stay at
  // 250% and draw all of its power even then; other machines are slowed down and draw less.
  function atTier(data, tier) {
    const best = (kind) => data.lines.filter((l) => l.kind === kind && l.tier_unlocked <= tier)
      .reduce((a, b) => (b.rate_per_min > a.rate_per_min ? b : a), { kind, name: "", rate_per_min: 0 });
    const belt = best("belt"), pipe = best("pipe");
    const fluids = new Set(data.item_tiers.filter((i) => i.fluid).map((i) => i.item));
    const lineOf = (item) => (fluids.has(item) ? pipe : belt);

    const byId = new Map(data.recipes.filter((r) => r.tier_unlocked <= tier && r.tier_last >= tier)
      .map((r) => [r.recipe_id, { ...r, speed: 1, limited_by: null }]));
    const io = data.recipe_io.filter((l) => byId.has(l.recipe_id));
    for (const l of io) {
      const r = byId.get(l.recipe_id), line = lineOf(l.item), speed = line.rate_per_min / Math.abs(l.rate_per_min);
      if (speed < r.speed) Object.assign(r, { speed, limited_by: line.kind });
    }
    return {
      belt, pipe, lineOf,
      recipes: [...byId.values()].map((r) => {
        const draw = r.is_extraction ? 1 : r.speed ** POWER_EXPONENT;
        return { ...r, power_mw: r.power_mw * draw, power_mw_peak: r.power_mw_peak * draw };
      }),
      recipe_io: io.map((l) => ({ ...l, rate_per_min: l.rate_per_min * byId.get(l.recipe_id).speed })),
    };
  }

  // Throws an Error with a readable message when the request makes no sense
  function check(data, r) {
    const amount = (value, name) => {
      if (!(value >= 0.001 && value <= MAX)) throw new Error(`${name}: enter a number from 0.001 to ${MAX}.`);
    };
    const range = (value, name, high) => {
      if (!(value >= 0 && value <= high)) throw new Error(`${name}: enter a number from 0 to ${high}.`);
    };
    const wanted = { ...r.targets, ...r.maximize };
    const firstGenerator = Math.min(...data.generators.filter((g) => !g.node).map((g) => g.tier_unlocked));   // geysers aside
    if (POWER in wanted && r.tier < firstGenerator) throw new Error(`Tier ${r.tier} has no automated generators. They start at Tier ${firstGenerator}.`);
    if (Object.keys(wanted).length === 0) throw new Error("Set an amount or pick an item to maximize.");
    for (const [name, value] of Object.entries(wanted)) {
      amount(value, name);
      const known = data.item_tiers.find((i) => i.item === name);
      if (!known) throw new Error(`Unknown item: ${name}.`);
      if (known.tier > r.tier) throw new Error(`${name} needs Tier ${known.tier}.`);
    }
    for (const [name, nodes] of Object.entries(r.resources ?? {})) for (const n of [nodes].flat()) range(n, name, 10000);
    for (const n of r.geysers ?? []) range(n, "Geysers", 10000);
    range(r.power_slack * 100, "Headroom", 1000);
    range(r.base_power, "Already on the grid", MAX);
    if (r.base_power === 0 && r.tier < firstGenerator)
      throw new Error(`Tier ${r.tier} has no automated generators, so enter the power you already have on the grid.`);
    if (Object.keys(r.maximize).length > 0 && !r.resources)
      throw new Error("Making as much as possible needs at least one node.");
  }

  // request: tier, targets {item: per minute}, maximize {item: weight}, minimize "power" | "inputs"
  //          (Electricity counts as an item, in MW),
  //          resources {raw: [impure, normal, pure] nodes, for Crude Oil optionally followed by
  //          the same three for wells} (left out = none, except Water: a
  //          number of extractors, left out = no limit) or null for no limits, which counts
  //          on normal nodes, power_slack, base_power, allow_waste_storage, use_peak_power,
  //          locked_recipes [ids not unlocked yet], geysers [impure, normal, pure] for geothermal
  //          (left out = none)
  function solve(highs, data, request) {
    check(data, request);
    const { tier, targets, maximize, minimize, resources, power_slack: slack, base_power: base } = request;

    const locked = new Set(request.locked_recipes);
    const here = atTier(data, tier);
    const recs = here.recipes.filter((r) => !locked.has(r.recipe_id))
      .map((r, k) => ({ ...r, v: "x" + k, mw: request.use_peak_power ? r.power_mw_peak : r.power_mw }));
    const geysers = (g) => request.geysers?.[NODES.indexOf(g.node)] ?? 0;
    const gens = data.generators.filter((g) => g.tier_unlocked <= tier && (!g.node || geysers(g) > 0))
      .map((g, k) => ({ ...g, v: "g" + k, power_mw: request.use_peak_power ? g.power_mw_low : g.power_mw }));
    const recById = new Map(recs.map((r) => [r.recipe_id, r]));
    const genById = new Map(gens.map((g) => [g.gen_id, g]));

    // One line per recipe or generator and item: who makes or uses how much
    const io = [
      ...here.recipe_io.filter((l) => recById.has(l.recipe_id)).map((l) => ({ of: recById.get(l.recipe_id), item: l.item, rate: l.rate_per_min })),
      ...data.generator_io.filter((l) => genById.has(l.gen_id)).map((l) => ({ of: genById.get(l.gen_id), item: l.item, rate: l.rate_per_min })),
    ];
    const power = !(POWER in targets || POWER in maximize) ? [] : [
      ...recs.map((r) => ({ of: r, item: POWER, rate: -r.mw })), ...gens.map((g) => ({ of: g, item: POWER, rate: g.power_mw })),
    ];
    const items = [...new Set([...io, ...power].map((l) => l.item))].sort();
    const y = new Map(items.map((item, k) => [item, "y" + k]));   // net output per item
    if (![...Object.keys(targets), ...Object.keys(maximize)].every((item) => y.has(item))) return CANNOT_MAKE;
    const extraction = io.filter((l) => l.of.is_extraction);
    const inputs = extraction.filter((l) => l.item !== FREE_INPUT);

    // Mass balance per item: made - used - net output = 0
    const rows = items.map((item, k) =>
      `m${k}: ${terms([...[...io, ...power].filter((l) => l.item === item).map((l) => [l.rate, l.of.v]), [-1, y.get(item)]])} = 0`);
    // Targets: net output >= share * amount
    Object.entries(targets).forEach(([item, amount], k) => rows.push(`t${k}: ${terms([[1, y.get(item)], [-amount, "share"]])} >= 0`));
    // Power: generated + base >= (1 + slack) * consumed
    rows.push(`p: ${terms([...recs.map((r) => [-(1 + slack) * r.mw, r.v]), ...gens.map((g) => [g.power_mw, g.v])])} >= ${-base}`);

    // Goal (the solver maximises, so anything minimised is negative)
    const cost = new Map([...recs.map((r) => [r.v, -TIE_BREAKER * r.mw]), ...gens.map((g) => [g.v, -TIE_BREAKER * g.power_mw])]);
    if (Object.keys(maximize).length > 0) {
      for (const [item, weight] of Object.entries(maximize)) cost.set(y.get(item), weight);
    } else if (minimize === "inputs") {
      for (const l of inputs) cost.set(l.of.v, cost.get(l.of.v) - l.rate);
    } else {
      for (const r of recs) cost.set(r.v, -r.mw);
    }

    // Extraction: one machine per node, so the nodes given cap the machines
    const limits = extraction.map((l) => {
      const { node, v } = l.of;
      const given = resources?.[l.item];
      if (!node) return given === undefined ? null : `${v} <= ${given}`;
      if (!resources) return node === "normal" ? null : `${v} = 0`;
      return `${v} <= ${given?.[NODES.indexOf(node)] ?? 0}`;
    }).filter(Boolean);
    for (const g of gens) if (g.node) limits.push(`${g.v} <= ${geysers(g)}`);

    const run = (objective, share) => highs.solve([
      "Maximize", ` goal: ${objective}`, "Subject To", ...rows.map((r) => " " + r), "Bounds", ` ${share}`, ...limits.map((l) => " " + l),
      ...(request.allow_waste_storage ? [] : WASTE_ITEMS.filter((w) => y.has(w) && !(w in maximize)).map((w) => ` ${y.get(w)} <= ${targets[w] ?? 0}`)),
      "End",
    ].join("\n"), { output_flag: false, time_limit: 20 });

    const best = run(terms([...cost].map(([name, c]) => [c, name])), "share = 1");
    if (best.Status !== "Optimal") {
      if (Object.keys(targets).length === 0) throw new Error(`The solver stopped without an answer (${best.Status}).`);
      // The targets do not fit: find how much of them does
      const partial = run("+ 1 share", "0 <= share <= 1");
      if (partial.Status !== "Optimal") throw new Error(`The solver stopped without an answer (${partial.Status}).`);
      const share = Math.floor(1000 * partial.Columns.share.Primal) / 1000;
      return {
        status: "infeasible", share_possible: share,
        message: share > 0
          ? `Your resources and power only cover ${(100 * share).toFixed(1)}% of the target: ` +
            Object.entries(targets).map(([item, amount]) => `${item} ${amountText(item, amount * share)}`).join(", ")
          : CANNOT_MAKE.message,
      };
    }

    const value = (name) => best.Columns[name]?.Primal ?? 0;
    for (const unit of [...recs, ...gens]) unit.count = value(unit.v);
    const consumed = sum(recs.map((r) => r.count * r.mw));
    const generated = sum(gens.map((g) => g.count * g.power_mw));
    const activeRecs = recs.filter((r) => r.count > ACTIVE_TOL);
    const activeGens = gens.filter((g) => g.count > ACTIVE_TOL);
    const asked = (item) => item in targets || item in maximize;
    const outputs = items.map((item) => ({ item, rate_per_min: value(y.get(item)) }))
      .filter((o) => o.rate_per_min > ACTIVE_TOL)
      .sort((a, b) => asked(b.item) - asked(a.item) || b.rate_per_min - a.rate_per_min);
    if (Object.keys(targets).length === 0 && !outputs.some((o) => asked(o.item)))
      return Object.keys(maximize).join() === POWER ? NO_POWER : CANNOT_MAKE;

    return {
      status: "optimal",
      power: {
        consumed_mw: round(consumed, 2), slack_pct: 100 * slack, required_with_slack: round(consumed * (1 + slack), 2),
        generated_mw: round(generated, 2), base_power_mw: base, headroom_mw: round(generated + base - consumed, 2),
      },
      inputs: [...new Set(extraction.map((l) => l.item))].map((item) => ({   // impure, normal and pure together
        item, rate_per_min: round(sum(extraction.filter((l) => l.item === item).map((l) => l.rate * l.of.count)), 4),
      })).filter((i) => i.rate_per_min > ACTIVE_TOL),
      outputs: outputs.map((o) => ({ ...o, rate_per_min: round(o.rate_per_min, 4) })),
      machines: activeRecs.map((r) => ({
        recipe_id: r.recipe_id, name: r.name, building: r.building, is_alternate: r.is_alternate,
        machines: round(r.count, 4), mw_used: round(r.count * r.mw, 2), limited_by: r.limited_by,
      })),
      generators: activeGens.map((g) => ({ gen_id: g.gen_id, name: g.name, machines: round(g.count, 4), mw_generated: round(g.count * g.power_mw, 2) })),
      ...processGraph(activeRecs, activeGens, outputs, io, here.lineOf),
    };
  }

  // Nodes, edges and a Mermaid flowchart. Each producer's flow of an item is shared
  // across its consumers in proportion. An item with 3+ producers and 3+ consumers
  // goes through one shared node, which avoids a tangle of crossing edges. An edge
  // says how many belts or pipes it needs when one is not enough.
  function processGraph(recs, gens, outputs, io, lineOf) {
    const safe = (text) => text.replace(/[^A-Za-z0-9]/g, "_");
    const show = (x) => (x < 0.1 ? String(Number(x.toPrecision(2))) : x.toFixed(1));
    const idOf = (unit) => (unit.gen_id ? "G_" + safe(unit.gen_id) : "R_" + safe(unit.recipe_id));

    const nodes = [
      ...recs.map((r) => ({ id: idOf(r), type: "recipe", name: r.name, label: `${r.name}<br/>${r.count.toFixed(2)}x ${r.building} (${show(r.count * r.mw)} MW)` })),
      ...gens.map((g) => ({ id: idOf(g), type: "generator", name: g.name, label: `${g.name}<br/>${g.count.toFixed(2)}x (+${show(g.count * g.power_mw)} MW)` })),
      ...outputs.map((o) => ({ id: "OUT_" + safe(o.item), type: "output", name: o.item, label: `Output: ${o.item}<br/>${show(o.rate_per_min)}${o.item === POWER ? " MW" : "/min"}` })),
    ];

    const active = new Set([...recs, ...gens]);
    // Each generator's share of the electricity that goes out
    const out = outputs.find((o) => o.item === POWER)?.rate_per_min ?? 0;
    const generated = sum(gens.map((g) => g.count * g.power_mw));
    const flows = [
      ...io.filter((l) => active.has(l.of)).map((l) => ({ id: idOf(l.of), item: l.item, rate: l.rate * l.of.count })),
      ...(out > 0 ? gens.map((g) => ({ id: idOf(g), item: POWER, rate: (out * g.count * g.power_mw) / generated })) : []),
      ...outputs.map((o) => ({ id: "OUT_" + safe(o.item), item: o.item, rate: -o.rate_per_min })),
    ];
    let edges = [];
    for (const item of new Set(flows.map((f) => f.item))) {
      const made = flows.filter((f) => f.item === item && f.rate > ACTIVE_TOL);
      const used = flows.filter((f) => f.item === item && f.rate < -ACTIVE_TOL);
      if (made.length === 0 || used.length === 0) continue;
      if (made.length >= 3 && used.length >= 3) {
        const pool = "POOL_" + safe(item);
        nodes.push({ id: pool, type: "pool", name: item, label: item });
        edges.push(...made.map((m) => ({ from: m.id, to: pool, item, rate: m.rate })), ...used.map((u) => ({ from: pool, to: u.id, item, rate: -u.rate })));
      } else {
        const total = sum(used.map((u) => -u.rate));
        for (const u of used) for (const m of made) edges.push({ from: m.id, to: u.id, item, rate: (m.rate * -u.rate) / total });
      }
    }
    edges = edges.filter((e) => e.rate > ACTIVE_TOL).map((e) => {
      if (e.item === POWER) return { ...e, lines: 1, line: null };
      const line = lineOf(e.item), lines = Math.ceil(e.rate / line.rate_per_min - 1e-3);
      return { ...e, lines: Math.max(1, lines), line: line.kind };
    });

    // The electricity path: generators, what they give, and everything whose output ends up in one
    const path = new Set(nodes.filter((n) => n.type === "generator" || (n.type === "output" && n.name === POWER)).map((n) => n.id));
    for (let size = -1; size !== path.size;) {
      size = path.size;
      for (const e of edges) if (path.has(e.to)) path.add(e.from);
    }
    for (const n of nodes) n.power = path.has(n.id);
    for (const e of edges) e.power = path.has(e.to);
    const ids = (isGenerator) => nodes.filter((n) => n.power && (n.type === "generator") === isGenerator).map((n) => n.id).join(",");
    const green = path.size === 0 ? [] : [
      "  classDef power fill:#277a43,stroke:#277a43,color:#ffffff",
      "  classDef feeds stroke:#3fa45f,stroke-width:4px",
      `  class ${ids(true)} power`,
      ...(ids(false) ? [`  class ${ids(false)} feeds`, `  linkStyle ${edges.flatMap((e, k) => (e.power ? [k] : [])).join(",")} stroke:#3fa45f,stroke-width:3px`] : []),
    ];

    const shape = { recipe: ['["', '"]'], generator: ['(["', '"])'], output: ['[["', '"]]'], pool: ['(("', '"))'] };
    const mermaid = ["flowchart LR",
      ...nodes.map((n) => `  ${n.id}${shape[n.type][0]}${n.label.replace(/"/g, "#quot;")}${shape[n.type][1]}`),
      ...edges.map((e) => `  ${e.from} -->|"${show(e.rate)}${e.item === POWER ? " MW" : "/m " + e.item}${e.lines > 1 ? ` (${e.lines} ${e.line}s)` : ""}"| ${e.to}`),
      ...green,
    ].join("\n");
    return { nodes, edges: edges.map((e) => ({ ...e, rate: round(e.rate, 4) })), mermaid };
  }

  return { solve, atTier, FREE_INPUT, POWER, NODES };
})();

if (typeof module !== "undefined") module.exports = SatisfactorySolver;   // for the Node test
