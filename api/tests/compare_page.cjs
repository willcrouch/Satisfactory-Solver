// Called by compare_page.R with the cases and R's answers
const fs = require("fs"), path = require("path");
if (require("../stamp_page.cjs").isStale()) {
  console.log("The page changed: run node api/stamp_page.cjs");
  process.exit(1);
}
const docs = path.join(__dirname, "..", "..", "docs");
const solver = require(path.join(docs, "solver.js"));
const data = JSON.parse(fs.readFileSync(path.join(docs, "game_data.json"), "utf8"));
const { cases, expected, tiers } = JSON.parse(fs.readFileSync(process.argv[2], "utf8"));

const near = (a, b) => Math.abs(a - b) <= 0.02 + 1e-4 * Math.abs(b);
require(path.join(docs, "vendor", "highs-1.16.1", "highs.js"))().then((highs) => {
  let failed = 0;
  tiers.forEach((want, tier) => {
    const got = solver.atTier(data, tier), same = (a, b) => Math.abs(a - b) <= 1e-9 * Math.max(1, Math.abs(b));
    const ok = got.belt.rate_per_min === want.belt && got.pipe.rate_per_min === want.pipe &&
      got.recipes.length === want.recipes.length && got.recipe_io.length === want.flows.length &&
      want.recipes.every((r, k) => got.recipes[k].recipe_id === r.recipe_id && ["speed", "power_mw", "power_mw_peak"].every((f) => same(got.recipes[k][f], r[f]))) &&
      want.flows.every((l, k) => got.recipe_io[k].recipe_id === l.recipe_id && got.recipe_io[k].item === l.item && same(got.recipe_io[k].rate_per_min, l.rate_per_min));
    if (!ok) { failed++; console.log("DIFFERS: the recipes at Tier " + tier); }
  });
  const count = {};
  cases.forEach((request, k) => {
    const want = expected[k];
    let got, ok;
    try {
      got = solver.solve(highs, data, { resources: null, ...request });
      ok = got.status === want.status;
      if (ok && got.status === "infeasible") ok = near(got.share_possible, want.share);
      else if (ok) {
        const ore = got.inputs.filter((i) => i.item !== "Water").reduce((a, i) => a + i.rate_per_min, 0);
        const made = (item) => got.outputs.find((o) => o.item === item)?.rate_per_min ?? 0;
        ok = Object.entries(want.made).every(([item, rate]) => near(made(item), rate ?? 0));
        // Compare what the goal fixes: equally good plans may differ in the rest
        if (request.max_power) ok = near(got.power.headroom_mw, want.left);
        else if (Object.keys(request.maximize).length === 0) ok &&= request.minimize === "power" ? near(got.power.consumed_mw, want.consumed) : near(ore, want.ore);
      }
    } catch (error) { got = { status: "error", message: error.message }; ok = false; }
    count[got.status] = (count[got.status] ?? 0) + 1;
    if (!ok) { failed++; if (failed <= 8) console.log("DIFFERS", JSON.stringify(request).slice(0, 220), "\n   R:", JSON.stringify(want), "\n   page:", JSON.stringify({ status: got.status, message: got.message, power: got.power, outputs: got.outputs })?.slice(0, 300)); }
  });
  console.log(`${cases.length} cases ${JSON.stringify(count)}: ${failed ? failed + " differ" : "the page and R agree on all of them"}`);
  process.exit(failed ? 1 : 0);
});
