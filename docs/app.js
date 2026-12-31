"use strict";

const STORE = "satisfactory-solver";
const PURITY = ["Impure", "Normal", "Pure"];
const PRESETS = {         // nodes: [impure, normal, pure]
  "Starter T3": { "Iron Ore": [1, 0, 0], "Copper Ore": [1, 0, 0], "Limestone": [1, 0, 0], "Coal": [1, 0, 0] },
  "Midgame T6": { "Iron Ore": [0, 2, 0], "Copper Ore": [1, 0, 0], "Limestone": [0, 1, 0], "Coal": [0, 1, 0], "Crude Oil": [0, 1, 0] },
  "Endgame T9": {
    "Iron Ore": [0, 0, 5], "Copper Ore": [0, 1, 2], "Limestone": [0, 1, 2], "Coal": [0, 1, 2], "Caterium Ore": [0, 0, 1], "Raw Quartz": [0, 0, 1],
    "Sulfur": [0, 0, 1], "Bauxite": [0, 0, 1], "Uranium": [1, 0, 0], "SAM": [0, 1, 0], "Crude Oil": [0, 0, 3], "Nitrogen Gas": [0, 0, 4],
  },
};
// Every node on the game's map: [impure, normal, pure]
const WHOLE_MAP = {
  "Iron Ore": [39, 42, 46], "Copper Ore": [13, 29, 13], "Limestone": [15, 50, 29], "Coal": [15, 31, 16], "Caterium Ore": [0, 9, 8],
  "Raw Quartz": [3, 7, 7], "Sulfur": [6, 5, 5], "Bauxite": [5, 6, 6], "Uranium": [3, 2, 0], "SAM": [10, 6, 3],
  "Crude Oil": [10, 12, 8], "Crude Oil wells": [8, 6, 4], "Nitrogen Gas": [2, 7, 36],
  "Geysers": [9, 13, 9],
};

const VERSION = document.documentElement.dataset.version;   // set by api/stamp_page.cjs

const $ = (id) => document.getElementById(id);
// All item and recipe text goes through textContent, never innerHTML
const el = (tag, props = {}, ...children) => {
  const node = Object.assign(document.createElement(tag), props);
  node.append(...children);
  return node;
};
const num = (x, digits = 1) =>
  x.toLocaleString("en-US", { minimumFractionDigits: digits, maximumFractionDigits: x !== 0 && Math.abs(x) < 0.1 ? 4 : digits });

// ---------------------------------------------------------------- state
const state = Object.assign({
  tier: 4, goals: [{ item: "Motor", how: "amount", value: 10 }], minimize: "power",
  limited: false, nodes: {}, water: "", off: [], slack: 5, base: 0, peak: false, waste: false,
  tab: "items", power: { nodes: { "Coal": [0, 1, 0] }, water: "" },
}, load());
let highs = null;     // the HiGHS solver, once loaded
let data = null;      // game_data.json: recipes, generators, item tiers
let here = null;      // recipes, belt and pipe at the chosen tier
let sources = [];     // rows of nodes: {name, item, tier, rates [impure, normal, pure], none while locked}
let geysers = null;   // the same for Geothermal Generators, with MW as rates
let answer = null;    // last successful solve
let zoom = 1;

function load() {
  try { return JSON.parse(localStorage.getItem(STORE)) || {}; } catch { return {}; }
}
function save() {
  try { localStorage.setItem(STORE, JSON.stringify(state)); } catch { /* private window: nothing to keep */ }
}
function changed() {
  save();
  if (answer) $("results").classList.add("stale");
}

// ---------------------------------------------------------------- start
async function start() {
  try {
    [data, highs] = await Promise.all([
      fetch("game_data.json?v=" + VERSION).then((r) => { if (!r.ok) throw new Error("game data: " + r.status); return r.json(); }),
      loadSolver(),
    ]);
  } catch (error) {
    console.error(error);
    setStatus("off", "Not loaded");
    say("The solver did not load. Reload the page; if that does not help, try another browser.", true);
    return;
  }
  const geo = data.generators.filter((g) => g.node);
  geysers = { name: "Geysers", tier: geo[0].tier_unlocked, rates: geo.map((g) => g.power_mw) };
  setStatus("on", "Solver ready");
  $("solve").disabled = false;
  render();
}
// Miners, belts and pipes get better with the tier, and with them what a node gives
function readTier() {
  here = SatisfactorySolver.atTier(data, state.tier);
  const itemOf = new Map(data.recipe_io.map((l) => [l.recipe_id, l.item]));   // an extractor has one line: what it gives
  const rateOf = new Map(here.recipe_io.map((l) => [l.recipe_id, l.rate_per_min]));
  sources = [];
  for (const r of data.recipes.filter((r) => r.is_extraction && r.node)) {
    const item = itemOf.get(r.recipe_id);
    const name = r.node.endsWith(" well") ? item + " wells" : item;
    let row = sources.find((s) => s.name === name);
    if (!row) sources.push(row = { name, item, tier: r.tier_unlocked, rates: [] });
    if (rateOf.has(r.recipe_id)) row.rates.push(rateOf.get(r.recipe_id));
  }
}
// Browsers may keep an open or cached page for a while, so ask the site what is current
async function checkVersion() {
  try {
    const response = await fetch("version.txt", { cache: "no-store" });
    if (response.ok) $("update").hidden = (await response.text()).trim() === VERSION;
  } catch { /* offline: keep working with what is loaded */ }
}
// highs.js names its loader "Module"
const loadSolver = () => Module({ locateFile: (file) => "vendor/highs-1.16.1/" + file });

function setStatus(kind, text) {
  $("dot").className = "dot " + kind;
  $("status").textContent = text;
}
function say(text, bad = false) {
  $("message").textContent = text;
  $("message").className = bad ? "message bad" : "message";
  $("message").hidden = !text;
}

// ---------------------------------------------------------------- controls
const onPower = () => state.tab === "power";
const area = () => (onPower() ? state.power : state);   // each tab keeps its own nodes and water
const wholeMap = () => Boolean(area().map) && (onPower() || state.limited || maximizing());
const nodesOf = (name) => {
  if (wholeMap()) return WHOLE_MAP[name] ?? [0, 0, 0];
  return Array.isArray(area().nodes[name]) ? area().nodes[name] : ["", "", ""];
};
const amountOf = ({ name, rates }) => rates.reduce((total, rate, k) => total + rate * (Number(nodesOf(name)[k]) || 0), 0);
const waterRate = () => data.recipe_io.find((l) => l.item === SatisfactorySolver.FREE_INPUT && l.rate_per_min > 0).rate_per_min;
const alternates = () => data.recipes.filter((r) => r.is_alternate && r.tier_unlocked <= state.tier)
  .map((r) => ({ id: r.recipe_id, name: r.name.replace(/ \(Alt\)$/, "") })).sort((a, b) => a.name.localeCompare(b.name));
const itemsAtTier = () =>
  data.item_tiers.filter((i) => i.tier <= state.tier && !data.raw_resources.includes(i.item))
    .map((i) => i.item).sort((a, b) => a.localeCompare(b));
const isPower = (item) => item === SatisfactorySolver.POWER;   // counted in MW, not per minute
const tierOf = (name) => data.item_tiers.find((i) => i.item === name)?.tier ?? 0;
// With electricity in the mix, an item starts at a weight that uses up leftovers and no fuel
const LEFTOVER_WEIGHT = 5;
function startWeights() {
  if (!state.goals.some((g) => g.how === "max" && isPower(g.item))) return;
  for (const g of state.goals) if (g.how === "max" && !isPower(g.item) && Number(g.value) === 1) g.value = LEFTOVER_WEIGHT;
}
const maximizing = () => state.goals.some((g) => g.how === "max");

function render() {
  readTier();
  const items = itemsAtTier();
  for (const g of state.goals) if (!items.includes(g.item)) g.item = items.includes("Motor") ? "Motor" : items[0];

  const maxRows = state.goals.filter((g) => g.how === "max").length;
  const power = onPower();
  for (const id of ["goal-section", "limited-row", "grid"]) $(id).hidden = power;
  $("goals").disabled = $("grid").disabled = power;   // a hidden field with a bad number would block Solve
  $("whole-map").checked = Boolean(area().map);
  for (const button of $("presets").children) button.hidden = wholeMap() || (power && button.textContent in PRESETS);
  $("goals").replaceChildren(...state.goals.map((g, i) => goalRow(g, i, items, maxRows)));

  const max = maxRows > 0;
  $("minimize").disabled = max;
  const maxPower = state.goals.some((g) => g.how === "max" && isPower(g.item));
  $("goal-hint").textContent = maxPower && maxRows > 1
    ? `An item's weight is how many MW one a minute is worth to you. ${LEFTOVER_WEIGHT} turns leftover Polymer Resin into Plastic or Rubber and leaves the generators their fuel; higher weights start to take it. Set amounts if you need a mix.`
    : maxPower ? "Amounts are met in the way that leaves the most electricity, so leftovers such as Polymer Resin are used first."
    : maxRows > 1 ? "Weights say how much each item is worth. The solver may put everything into the best one, so set amounts if you need a mix."
    : max ? "Amounts are met first, then the rest goes into the item you want most of."
      : "Leftover by-products are allowed.";

  $("limited").checked = state.limited || max;
  $("limited").disabled = max;
  $("resource-panel").hidden = $("resource-panel").disabled = !power && !$("limited").checked;
  $("resource-hint").textContent = power
    ? "Enter the nodes in this area; blank means none. The answer is the most electricity they can give your grid, after the area's own machines are paid for."
    : max ? "Making as much as possible needs limits. Enter how many nodes you can use; blank means none."
      : state.limited ? "Enter how many nodes you can use; blank means none."
        : "No limits: the answer tells you what you need, counting on normal nodes.";
  const mark = (line) => `${num(line.rate_per_min, 0)} a minute (${line.name.match(/Mk\.\d/)})`;
  const miner = here.recipes.find((r) => r.is_extraction && r.building.startsWith("Miner")).building;
  $("tier-hint").textContent = `Counts on ${miner}, belts of ${mark(here.belt)}${here.pipe.name ? ` and pipes of ${mark(here.pipe)}` : ""}. ` +
    "Each machine gets one belt or pipe per item, and no more than that gets through. Buildings and recipes above this tier are left out.";
  const rates = (label, name) => {
    const { tier, rates } = sources.find((s) => s.name === name);
    return tier > state.tier ? [] : [`${label} ${rates.map((r) => num(r, 0)).join(" / ")}`];
  };
  $("rates-hint").textContent = `Per impure / normal / pure node at Tier ${state.tier}, one extractor each at 250%, less what its belt or pipe cannot take: ` +
    [...rates("ore", "Iron Ore"), ...rates("oil", "Crude Oil"), ...rates("wells and nitrogen", "Nitrogen Gas")].join(", ") + "." +
    (tierOf(SatisfactorySolver.FREE_INPUT) > state.tier ? "" : ` A Water Extractor gives ${num(waterRate(), 0)}.`);
  const heads = (unit) => [el("span"), ...PURITY.map((p) => el("span", { className: "head", textContent: p })), el("span", { className: "head num", textContent: unit })];
  $("resources").replaceChildren(...heads("Per min"), ...sources.flatMap(nodeRow), ...waterRow());

  const locked = geysers.tier > state.tier;
  $("geo-label").textContent = "Include geothermal generators" + (locked ? ` (Tier ${geysers.tier})` : "");
  $("geo").disabled = locked;
  $("geo").checked = geothermal();
  $("geo-panel").hidden = $("geo-panel").disabled = !geothermal();
  $("geysers").replaceChildren(...heads("MW"), ...(locked ? [] : nodeRow(geysers)));
  $("geo-hint").textContent = `One generator per geyser: ${geysers.rates.join(" / ")} MW on average, swinging from half to one and a half times that. Planning for peak draw counts the lowest.`;
  renderAlternates();
}
const geothermal = () => Boolean(area().geo) && geysers.tier <= state.tier;

const lockedRow = (name, tier) => [el("span", { textContent: name }), el("span", { className: "locked", textContent: "Unlocks at Tier " + tier })];
const countBox = (id, label, value, onInput) => {
  const input = el("input", { type: "number", min: 0, max: 500, step: 1, id, ariaLabel: label, value });
  input.addEventListener("input", () => { onInput(input.value); changed(); });
  return input;
};

function nodeRow(source) {
  const { name, tier } = source;
  if (tier > state.tier) return lockedRow(name, tier);
  const total = el("output", { className: "num", textContent: num(amountOf(source), 0) });
  const boxes = PURITY.map((purity, k) => countBox(`n-${name.replace(/\W/g, "")}-${k}`, `${name}, ${purity.toLowerCase()} nodes`, nodesOf(name)[k] || "", (value) => {
    area().nodes[name] = nodesOf(name).map((old, j) => (j === k ? value : old));
    total.textContent = num(amountOf(source), 0);
  }));
  for (const box of boxes) box.disabled = wholeMap();
  return [el("span", { textContent: name }), ...boxes, total];
}

function waterRow() {
  const name = SatisfactorySolver.FREE_INPUT;
  if (tierOf(name) > state.tier) return lockedRow(name, tierOf(name));
  const show = () => (area().water === "" ? "Any" : num(Number(area().water) * waterRate(), 0));
  const total = el("output", { className: "num", textContent: show() });
  const box = countBox("n-Water", "Water Extractors", area().water, (value) => { area().water = value; total.textContent = show(); });
  box.placeholder = "Extractors (blank: no limit)";
  box.className = "wide";
  return [el("span", { textContent: name }), box, total];
}

function renderAlternates() {
  const list = alternates();
  const count = () => { $("alt-count").textContent = `${list.filter((r) => !state.off.includes(r.id)).length} of ${list.length} on`; };
  $("alt-list").replaceChildren(...list.map((r) => {
    const box = el("input", { type: "checkbox", checked: !state.off.includes(r.id) });
    box.addEventListener("change", () => {
      state.off = box.checked ? state.off.filter((id) => id !== r.id) : [...state.off, r.id];
      count(); changed();
    });
    return el("label", { className: "check" }, box, r.name);
  }));
  count();
}

function goalRow(g, index, items, maxRows) {
  const later = data.item_tiers.filter((i) => i.tier > state.tier && !data.raw_resources.includes(i.item))
    .sort((a, b) => a.tier - b.tier || a.item.localeCompare(b.item));
  const item = el("select", { ariaLabel: "Item" },
    ...items.map((name) => el("option", { value: name, textContent: name })),
    ...(later.length ? [el("optgroup", { label: "Needs a higher tier" },
      ...later.map((i) => el("option", { value: i.item, textContent: `${i.item} (Tier ${i.tier})`, disabled: true })))] : []));
  item.value = g.item;
  item.addEventListener("change", () => {
    g.item = item.value; startWeights(); changed(); render();
    $("goals").children[index].querySelector("select").focus();
  });

  const remove = el("button", { type: "button", className: "quiet", textContent: "Remove", disabled: state.goals.length === 1 });
  remove.addEventListener("click", () => { state.goals.splice(index, 1); changed(); render(); });

  const how = el("select", { ariaLabel: "How much" },
    el("option", { value: "amount", textContent: isPower(g.item) ? "This many MW" : "This many per minute" }),
    el("option", { value: "max", textContent: isPower(g.item) ? "As much as possible" : "As many as possible" }));
  how.value = g.how;
  how.addEventListener("change", () => { g.how = how.value; if (g.how === "max") { g.value = 1; startWeights(); } changed(); render(); });

  const needsValue = g.how === "amount" || maxRows > 1;
  const value = el("input", { type: "number", min: 0, max: 1000000, step: "any", value: g.value, ariaLabel: g.how === "max" ? "Weight" : isPower(g.item) ? "Amount in MW" : "Amount per minute" });
  value.addEventListener("input", () => { g.value = value.value; changed(); });

  return el("div", { className: "goal" }, item, remove,
    el("div", { className: needsValue ? "how" : "how alone" }, how, ...(needsValue ? [value] : [])));
}

function setUp() {
  $("tier").append(...Array.from({ length: 10 }, (_, t) => el("option", { value: t, textContent: "Tier " + t })));
  $("tier").value = state.tier;
  $("slack").value = state.slack;
  $("base").value = state.base;
  $("peak").checked = state.peak;
  $("waste").checked = state.waste;
  for (const radio of document.getElementsByName("minimize")) {
    radio.checked = radio.value === state.minimize;
    radio.addEventListener("change", () => { state.minimize = radio.value; changed(); });
  }
  for (const radio of document.getElementsByName("tab")) {
    radio.checked = radio.value === state.tab;
    radio.addEventListener("change", () => { state.tab = radio.value; save(); if (data) { render(); solve(); } });
  }
  $("tier").addEventListener("change", () => { state.tier = Number($("tier").value); changed(); if (data) render(); });
  $("limited").addEventListener("change", () => { state.limited = $("limited").checked; changed(); render(); });
  $("whole-map").addEventListener("change", () => { area().map = $("whole-map").checked; changed(); render(); });
  $("geo").addEventListener("change", () => { area().geo = $("geo").checked; changed(); render(); });
  for (const id of ["slack", "base"]) $(id).addEventListener("input", () => { state[id] = $(id).value; changed(); });
  for (const id of ["peak", "waste"]) $(id).addEventListener("change", () => { state[id] = $(id).checked; changed(); });
  $("add-goal").addEventListener("click", () => {
    if (!data) return;
    const free = itemsAtTier().find((name) => !state.goals.some((g) => g.item === name));
    if (free) state.goals.push({ item: free, how: "amount", value: 10 });
    changed(); render();
  });

  const preset = (name, amounts) => {
    const button = el("button", { type: "button", className: "quiet", textContent: name });
    button.addEventListener("click", () => { area().nodes = { ...structuredClone(amounts), Geysers: nodesOf("Geysers") }; changed(); render(); });
    return button;
  };
  $("presets").append(...Object.entries(PRESETS).map(([name, amounts]) => preset(name, amounts)), preset("Clear all", {}));

  $("alt-all").addEventListener("click", () => {
    const shown = alternates().map((r) => r.id);
    state.off = state.off.filter((id) => !shown.includes(id));
    changed(); renderAlternates();
  });
  $("alt-none").addEventListener("click", () => {
    state.off = [...new Set([...state.off, ...alternates().map((r) => r.id)])];
    changed(); renderAlternates();
  });
  $("controls").addEventListener("submit", (event) => { event.preventDefault(); solve(); });
  $("reload").addEventListener("click", () => location.reload());
  document.addEventListener("visibilitychange", () => { if (!document.hidden) checkVersion(); });
  $("zoom-in").addEventListener("click", () => setZoom(zoom * 1.25));
  $("zoom-out").addEventListener("click", () => setZoom(zoom / 1.25));
  $("zoom-fit").addEventListener("click", () => setZoom(fitZoom()));
  $("toggle-text").addEventListener("click", () => {
    const text = $("map-text").hidden;
    $("map-text").hidden = !text;
    $("map").hidden = text;
    $("toggle-text").setAttribute("aria-pressed", text);
  });
  $("copy-map").addEventListener("click", async () => {
    let label = "Copied";
    try { await navigator.clipboard.writeText(answer.mermaid); } catch { label = "Copy blocked"; }
    $("copy-map").textContent = label;
    setTimeout(() => { $("copy-map").textContent = "Copy Mermaid"; }, 1500);
  });
}

// ---------------------------------------------------------------- solving
function buildRequest() {
  const targets = {}, maximize = {}, power = onPower();
  if (power) maximize[SatisfactorySolver.POWER] = 1;
  for (const g of power ? [] : state.goals) {
    const group = g.how === "max" ? maximize : targets;
    if (g.item in targets || g.item in maximize) throw new Error(`${g.item} is listed twice.`);
    group[g.item] = Number(g.value);
    if (!(group[g.item] > 0)) throw new Error(`Enter an amount above 0 for ${g.item}.`);
  }
  const request = {
    tier: state.tier, targets, maximize, minimize: state.minimize, resources: null,
    power_slack: power ? 0 : Number(state.slack) / 100, base_power: power ? 0 : Number(state.base),
    allow_waste_storage: state.waste, use_peak_power: state.peak, locked_recipes: state.off,
    geysers: geothermal() ? nodesOf("Geysers").map((n) => Number(n) || 0) : [0, 0, 0],
  };
  const anyGeyser = request.geysers.some((n) => n !== 0);
  if (geothermal() && !anyGeyser) throw new Error("Enter how many geysers you can use, or untick geothermal.");
  if (power || state.limited || maximizing()) {
    // Oil nodes and oil wells are two rows of one item: six counts
    request.resources = {};
    for (const s of sources.filter((s) => s.tier <= state.tier))
      request.resources[s.item] = [...(request.resources[s.item] ?? []), ...nodesOf(s.name).map((n) => Number(n) || 0)];
    for (const [item, nodes] of Object.entries(request.resources)) if (!nodes.some((n) => n !== 0)) delete request.resources[item];
    if (Object.keys(request.resources).length === 0 && !(anyGeyser && SatisfactorySolver.POWER in maximize)) throw new Error("Enter at least one node you can use.");
    const water = SatisfactorySolver.FREE_INPUT;
    if (area().water !== "" && tierOf(water) <= state.tier) request.resources[water] = Number(area().water);
  }
  return request;
}

async function solve() {
  checkVersion();
  $("solve").disabled = true;
  $("solve").textContent = "Solving";
  try {
    await new Promise((done) => setTimeout(done));   // let the button repaint first
    const result = SatisfactorySolver.solve(highs, data, buildRequest());
    if (result.status !== "optimal") throw new Error(result.message);
    answer = result;
    say("");
    await showAnswer();
  } catch (error) {
    answer = null;
    $("answer").hidden = true;
    say(error.message || "The solver hit an error. Try a different setup.", true);
    if (error instanceof WebAssembly.RuntimeError) highs = await loadSolver();   // a crashed solver cannot be reused
  }
  $("solve").disabled = false;
  $("solve").textContent = "Solve";
}

// ---------------------------------------------------------------- results
async function showAnswer() {
  const p = answer.power;
  const kpi = (name, mw) => el("div", {}, el("dt", { textContent: name }), el("dd", { textContent: num(mw) + " MW" }));
  const power = onPower();
  const asked = new Set(power ? [SatisfactorySolver.POWER] : state.goals.map((g) => g.item));
  $("kpis").replaceChildren(...(power ? [
    kpi("Left for your grid", p.headroom_mw), kpi("Generated", p.generated_mw), kpi("Used by this area", p.consumed_mw),
  ] : [
    kpi("Power used", p.consumed_mw),
    kpi(`Needed with ${num(p.slack_pct, 0)}% headroom`, p.required_with_slack),
    kpi(p.base_power_mw > 0 ? "Generated, plus grid" : "Generated", p.generated_mw + p.base_power_mw),
    asked.has(SatisfactorySolver.POWER) ? kpi("Left for your grid", p.generated_mw - p.consumed_mw) : kpi("Spare", p.headroom_mw),
  ]));

  const rates = (id, rows, note) => $(id).replaceChildren(
    el("thead", {}, el("tr", {}, el("th", { textContent: "Item" }), el("th", { className: "num", textContent: "Per minute" }))),
    el("tbody", {}, ...rows.map((r) => el("tr", { className: asked.has(r.item) ? "asked" : "" },
      el("td", { textContent: r.item + note(r.item) }), el("td", { className: "num", textContent: num(r.rate_per_min) + (isPower(r.item) ? " MW" : "") })))));
  rates("outputs", answer.outputs, (item) => (asked.has(item) ? "" : " (left over)"));
  rates("inputs", [...answer.inputs].sort((a, b) => b.rate_per_min - a.rate_per_min), () => "");
  if (answer.inputs.length === 0) $("inputs").replaceChildren(el("tbody", {}, el("tr", {}, el("td", { textContent: "Nothing" }))));   // geysers alone

  const heldBack = (m) => (m.machines > 0.999 ? m.limited_by : null);   // part of one machine still has room
  table("machines", answer.machines, [
    ["Recipe", (m) => m.name.replace(/ \(Alt\)$/, ""), (m) => [
      ...(m.is_alternate ? [el("span", { className: "alt", textContent: "ALT" })] : []),
      ...(heldBack(m) ? [el("span", { className: "alt limit", textContent: heldBack(m).toUpperCase() + " LIMIT" })] : []),
    ]],
    ["Building", (m) => m.building], ["Exact", (m) => m.machines, 2],
    ["Build", (m) => Math.ceil(m.machines - 1e-3), 0], ["MW", (m) => m.mw_used, 1],
  ]);
  const slowed = [...new Set(answer.machines.map(heldBack).filter(Boolean))].sort();
  $("limit-key").hidden = slowed.length === 0;
  $("limit-key").textContent = slowed.map((kind) => `${kind.toUpperCase()} LIMIT: held to the ${num(here[kind].rate_per_min, 0)} a minute that one ${here[kind].name} carries.`).join(" ");
  const [first, second] = power ? ["generators-section", "machines-section"] : ["machines-section", "generators-section"];
  $(first).after($(second));
  for (const id of ["machines", "generators"]) $(id + "-section").hidden = answer[id].length === 0;
  table("generators", answer.generators, [
    ["Generator", (g) => g.name], ["Exact", (g) => g.machines, 2],
    ["Build", (g) => Math.ceil(g.machines - 1e-3), 0], ["MW", (g) => g.mw_generated, 1],
  ]);

  const names = Object.fromEntries(answer.nodes.map((n) => [n.id, n.type === "output" ? "Output" : n.name]));
  $("map-text").replaceChildren(...answer.edges.map((e) => el("div", {
    className: e.power ? "feeds" : "",
    textContent: `${(num(e.rate) + (isPower(e.item) ? " MW" : "/m")).padStart(12)} ${e.item}${e.lines > 1 ? ` (${e.lines} ${e.line}s)` : ""}:  ${names[e.from]} → ${names[e.to]}`,
  })));
  $("power-key").hidden = !answer.nodes.some((n) => n.power);
  $("lines-key").hidden = !answer.edges.some((e) => e.lines > 1);

  $("answer").hidden = false;
  $("results").classList.remove("stale");
  await drawMap();
}

// columns: [heading, value, extra] where extra is decimals for a number, or a function adding nodes
function table(id, rows, columns, sort = null) {
  const sorted = sort === null ? rows : [...rows].sort((a, b) => {
    const [x, y] = [columns[sort.column][1](a), columns[sort.column][1](b)];
    return sort.direction * (typeof x === "number" ? x - y : x.localeCompare(y));
  });
  const isNum = (c) => typeof c[2] === "number";
  const head = columns.map((c, i) => {
    const button = el("button", { type: "button", textContent: c[0] + (sort?.column === i ? (sort.direction > 0 ? " ▲" : " ▼") : "") });
    const direction = sort?.column === i ? -sort.direction : isNum(c) ? -1 : 1;
    button.addEventListener("click", () => table(id, rows, columns, { column: i, direction }));
    return el("th", { className: isNum(c) ? "num" : "" }, button);
  });
  $(id).replaceChildren(
    el("thead", {}, el("tr", {}, ...head)),
    el("tbody", {}, ...sorted.map((r) => el("tr", {}, ...columns.map((c) => isNum(c)
      ? el("td", { className: "num", textContent: num(c[1](r), c[2]) })
      : el("td", {}, c[1](r), ...(c[2] ? c[2](r) : [])))))));
}

async function drawMap() {
  const map = $("map");
  if (typeof mermaid === "undefined") {
    map.textContent = "The map drawing library did not load. Use the text view instead.";
    return;
  }
  const dark = matchMedia("(prefers-color-scheme: dark)").matches;
  mermaid.initialize({
    startOnLoad: false, securityLevel: "strict", maxTextSize: 500000, maxEdges: 3000,
    flowchart: { useMaxWidth: false }, theme: "base",
    themeVariables: dark
      ? { background: "#1f2428", primaryColor: "#2b3238", primaryTextColor: "#e9ecee", primaryBorderColor: "#e8833a", lineColor: "#8f9aa4", edgeLabelBackground: "#1f2428" }
      : { background: "#ffffff", primaryColor: "#fdf1e8", primaryTextColor: "#1d2125", primaryBorderColor: "#e8833a", lineColor: "#6b757e", edgeLabelBackground: "#ffffff" },
  });
  try {
    const { svg } = await mermaid.render("process-map", answer.mermaid);
    map.innerHTML = svg;   // Mermaid's own output, sanitised by its strict mode
    setZoom(Math.max(0.7, fitZoom()));   // open readable; Fit shows the whole map
  } catch {
    map.textContent = "This map could not be drawn. Use the text view instead.";
  }
}
function setZoom(value) {
  const svg = $("map").querySelector("svg");
  if (!svg) return;
  zoom = Math.min(4, Math.max(0.05, value));
  const box = svg.viewBox.baseVal;
  svg.style.width = box.width * zoom + "px";
  svg.style.height = box.height * zoom + "px";
}
function fitZoom() {
  const svg = $("map").querySelector("svg");
  return svg ? Math.min(1, ($("map").clientWidth - 4) / svg.viewBox.baseVal.width) : 1;
}

setUp();
start();
checkVersion();
