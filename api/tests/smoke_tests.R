# api/tests/smoke_tests.R
# The plan's Tests A, B and C, then the goals.   Rscript api/tests/smoke_tests.R   (from any folder)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
api    <- if (length(script) == 1) dirname(dirname(normalizePath(script))) else "."  # by hand: from api/
source(file.path(api, "R", "solver.R"))
gd <- readRDS(file.path(api, "data", "game_data.rds"))

check <- function(what, ok) {
  cat(sprintf("  %-4s %s\n", if (isTRUE(ok)) "ok" else "FAIL", what))
  if (!isTRUE(ok)) failed <<- failed + 1
}
failed <- 0

made <- function(r, item) sum(r$outputs$rate_per_min[r$outputs$item == item])

# Rebuild the item totals from the reported machine counts, without the LP
check_books <- function(r, resources, tier, slack = 0.05) {
  here <- at_tier(gd, tier)
  m <- merge(here$recipe_io, r$machines[, c("recipe_id", "machines")])
  g <- merge(gd$generator_io, r$generators[, c("gen_id", "machines")])
  net <- tapply(c(m$rate_per_min * m$machines, g$rate_per_min * g$machines), c(m$item, g$item), sum)
  out <- setNames(r$outputs$rate_per_min, r$outputs$item)[names(net)]
  out[is.na(out)] <- 0
  check("every item balances: made - used = net output", max(abs(net - out)) < 0.1)
  if (POWER %in% r$outputs$item)
    check("electricity out is what was generated less what was used", abs(made(r, POWER) - (r$power$generated_mw - r$power$consumed_mw)) < 0.05)

  # One machine per node: never more extractors of a kind than nodes of that kind
  e <- merge(r$machines, gd$recipes[gd$recipes$is_extraction, c("recipe_id", "node")])
  e <- merge(e, gd$recipe_io)
  if (!is.null(resources)) {
    have <- mapply(function(item, node) {
      if (is.na(node)) resources[[item]] %||% Inf else c(resources[[item]], rep(0, 6))[match(node, NODES)]
    }, e$item, e$node)
    check("no more extractors than nodes", all(e$machines <= have + 1e-3))
  } else {
    check("without limits it counts on normal nodes", all(is.na(e$node) | e$node == "normal"))
  }

  p <- r$power
  check("power covers consumption plus headroom",
        p$generated_mw + p$base_power_mw >= p$consumed_mw * (1 + slack) - 0.05)
  check("the map's edges deliver what the recipes use",
        abs(sum(r$edges$rate[!startsWith(r$edges$from, "POOL_") & r$edges$item != POWER]) -
              sum(pmax(c(m$rate_per_min * m$machines, g$rate_per_min * g$machines), 0))) < 0.5)
}

show <- function(r) {
  p <- r$power
  cat(sprintf("  %s | %.1f MW used, %.1f MW made\n", r$status, p$consumed_mw, p$generated_mw))
  cat("  out:", paste(sprintf("%s %.2f/m", r$outputs$item, r$outputs$rate_per_min), collapse = ", "), "\n")
}

cat("Miners, belts and pipes by tier\n")
# By hand: miner at 250% (Mk.1 75/150/300, Mk.2 150/300/600, Mk.3 300/600/1200), cut to one belt
by_hand <- rbind(c(60, 60, 60), c(60, 60, 60), c(75, 120, 120), c(75, 120, 120), c(150, 270, 270),
                 c(150, 300, 480), c(150, 300, 480), c(150, 300, 600), c(300, 600, 780), c(300, 600, 1200))
ore_rates <- function(tier, item = "Iron Ore") {
  h <- at_tier(gd, tier)
  r <- h$recipes[h$recipes$is_extraction & h$recipes$recipe_id %in% h$recipe_io$recipe_id[h$recipe_io$item == item], ]
  h$recipe_io$rate_per_min[match(r$recipe_id[match(NODES[1:3], r$node)], h$recipe_io$recipe_id)]
}
check("an iron node gives what its miner and one belt allow, Tiers 0 to 9",
      max(abs(t(sapply(0:9, ore_rates)) - by_hand)) < 1e-9)
check("oil goes through one pipe: 150/300/300 at Tier 5, 150/300/600 at Tier 6",
      max(abs(c(ore_rates(5, "Crude Oil"), ore_rates(6, "Crude Oil")) - c(150, 300, 300, 150, 300, 600))) < 1e-9)
check("no machine moves more of an item than one belt or pipe carries, at any tier", all(vapply(0:9, function(tier) {
  h <- at_tier(gd, tier)
  all(abs(h$recipe_io$rate_per_min) <= h$carries[h$line_of(h$recipe_io$item)] + 1e-9)
}, logical(1))))
slowed <- function(tier) { h <- at_tier(gd, tier); h$recipes[!is.na(h$recipes$limited_by), ] }
for (tier in 0:9) cat(sprintf("  Tier %d slowed: %s\n", tier, paste(unique(sub("^[^,]*, ", "", slowed(tier)$name)), collapse = ", ")))
check("nothing is slowed at Tier 9", nrow(slowed(9)) == 0)
steel <- slowed(3)[slowed(3)$name == "Steel Screws (Alt)", ]
check("Steel Screws make 260 a minute, so a Tier 3 belt (120) slows them to 46%", abs(steel$speed - 120 / 260) < 1e-9)
check("and they draw 4 MW x 0.46^1.32", abs(steel$power_mw - 4 * (120 / 260)^1.321929) < 1e-9)
pure6 <- slowed(6)[slowed(6)$recipe_id == "ext_iron_pure_mk2", ]
check("a Tier 6 pure node still runs its Miner Mk.2 at 250%: 50.4 MW", abs(pure6$power_mw - 15 * 2.5^1.321929) < 1e-3)
check("every miner of a tier draws the same, belt limit or not", all(vapply(0:9, function(tier) {
  r <- at_tier(gd, tier)$recipes
  length(unique(round(r$power_mw[grepl("^Miner", r$building)], 9))) == 1
}, logical(1))))

cat("\nTest A: Tier 3 Cast Screw + Coal\n")
nodes <- function(per_min, rate = 600) c(0, per_min / rate, 0)   # as normal nodes: 120 at Tier 3, 300 at Tier 6, 600 at Tier 8
res <- list("Iron Ore" = nodes(120, 120), "Coal" = nodes(30, 120))
a <- solve_factory(gd, 3, res, maximize = list("Reinforced Iron Plate" = 1))
show(a)
check_books(a, res, 3)
check("makes Reinforced Iron Plate", made(a, "Reinforced Iron Plate") > 0)
# The plan expected Cast Screws here, but Stitched Iron Plate with Iron Wire makes
# more from the same ore (14.55/m against 11.19/m), so the check compares the two
io        <- gd$recipe_io
plate_ids <- io$recipe_id[io$item == "Reinforced Iron Plate" & io$rate_per_min > 0]
screw_ids <- io$recipe_id[io$item == "Screws" & io$rate_per_min > 0]
no_screws <- setdiff(plate_ids, io$recipe_id[io$item == "Screws" & io$rate_per_min < 0])
cast_only <- gd
cast_only$recipes <- gd$recipes[!gd$recipes$recipe_id %in%
                                  c(no_screws, setdiff(screw_ids, "Recipe_Alternate_Screw_C")), ]
a_cast <- solve_factory(cast_only, 3, res, maximize = list("Reinforced Iron Plate" = 1))
check("the Cast Screws route works", "Recipe_Alternate_Screw_C" %in% a_cast$machines$recipe_id)
check("the free choice beats the Cast Screws route",
      made(a, "Reinforced Iron Plate") > made(a_cast, "Reinforced Iron Plate"))
check("runs its own Coal Generators and Water Extractors",
      "gen_coal" %in% a$generators$gen_id && "ext_water" %in% a$machines$recipe_id)

cat("\nTest B: Tier 6 Heavy Modular Frame + Oil\n")
res <- list("Iron Ore" = nodes(1200, 300), "Copper Ore" = nodes(300, 300), "Limestone" = nodes(600, 300),
            "Coal" = nodes(600, 300), "Crude Oil" = nodes(300, 300))
b <- solve_factory(gd, 6, res, maximize = list("Heavy Modular Frame" = 1))
res_b <- res
show(b)
check_books(b, res, 6)
need <- b$edges$rate / ifelse(b$edges$line == "pipe", 600, 480)
check("arrows count their belts and pipes", any(b$edges$lines > 1) && all(b$edges$lines >= need - 0.002 & b$edges$lines < need + 1))
check("makes Heavy Modular Frame", made(b, "Heavy Modular Frame") > 0)
check("fuel generators run", any(grepl("^Fuel Generator", b$generators$name)))

cat("\nTest C: Tier 8 nuclear waste guard\n")
res <- setNames(rep(list(c(0, 8, 0)), 12), setdiff(gd$raw_resources, "Water"))
res[["Nitrogen Gas"]] <- c(0, 0, 16)
res[["Uranium"]] <- nodes(200)
res[["Coal"]] <- NULL                  # hardly anything else to burn, so most power has to be nuclear;
res[["Crude Oil"]] <- c(1, 0, 0)       # some oil, for the steel that Plutonium Fuel Rods need
c1 <- solve_factory(gd, 8, res, maximize = list("Computer" = 1, "Iron Plate" = 0.01))
show(c1)
check_books(c1, res, 8)
check("a nuclear plant runs", any(grepl("^Nuclear", c1$generators$name)))
check("nothing the AWESOME Sink refuses is left over", !any(c1$outputs$item %in% WASTE_ITEMS))
pu <- solve_factory(gd, 8, targets = list("Plutonium Pellet" = 10))
check("pellets can still be asked for, and stop at the amount", abs(made(pu, "Plutonium Pellet") - 10) < 0.01)

ore <- function(r) sum(r$inputs$rate_per_min[r$inputs$item != "Water"])
hmf <- list("Heavy Modular Frame" = 200)

cat("\nGoal 1: 200 Heavy Modular Frames, least electricity, then least inputs\n")
p <- solve_factory(gd, 6, targets = hmf, minimize = "power")
i <- solve_factory(gd, 6, targets = hmf, minimize = "inputs")
for (r in list(p, i)) {
  show(r)
  cat(sprintf("  raw inputs %.0f/m (water aside)\n", ore(r)))
  check_books(r, NULL, 6)
  check("makes 200", abs(made(r, "Heavy Modular Frame") - 200) < 0.01)
}
check("the least-electricity plan uses less power", p$power$consumed_mw < i$power$consumed_mw)
check("the least-inputs plan uses less ore", ore(i) < ore(p))

cat("\nGoal 2: a target that does not fit\n")
n <- solve_factory(gd, 6, res_b, hmf)
cat(" ", n$message, "\n")
check("says it is infeasible", n$status == "infeasible")
check("the share it names is the most that fits",
      abs(n$share_possible * 200 - made(b, "Heavy Modular Frame")) < 0.2)

cat("\nGoal 3: hold 10 frames, then as many Motors as possible\n")
m <- solve_factory(gd, 6, res_b, list("Heavy Modular Frame" = 10), maximize = list("Motor" = 1))
show(m)
check_books(m, res_b, 6)
check("holds the 10 frames", made(m, "Heavy Modular Frame") >= 10 - 0.01)
check("makes Motors as well", made(m, "Motor") > 1)

cat("\nNodes: 2 impure and 6 normal iron nodes are at most 8 miners\n")
res <- list("Iron Ore" = c(2, 6, 0), "Coal" = c(0, 0, 2), "Limestone" = c(0, 2, 0))
w <- solve_factory(gd, 4, res, maximize = list("Modular Frame" = 1))
show(w)
check_books(w, res, 4)
miners <- w$machines[grepl("Iron Ore", w$machines$name), ]
for (k in seq_len(nrow(miners))) cat(sprintf("  %s: %.2f, %.1f MW\n", miners$name[k], miners$machines[k], miners$mw_used[k]))
check("all 8 iron nodes are used, one miner each", abs(sum(miners$machines) - 8) < 1e-3)
check("they give 1,920 a minute: 2 x 150, and 6 x 270 that one Mk.3 belt carries", abs(w$inputs$rate_per_min[w$inputs$item == "Iron Ore"] - 1920) < 0.1)
check("all by Miner Mk.2, and only the normal nodes are held back by the belt",
      all(miners$building == "Miner Mk.2") && identical(is.na(miners$limited_by), grepl("impure", miners$name)))

cat("\nMost electricity from a set of nodes\n")
alts <- gd$recipes$recipe_id[gd$recipes$is_alternate]
left <- function(r) r$power$headroom_mw
net  <- function(tier, res, ...) {
  r <- solve_factory(gd, tier, res, maximize = list("Electricity" = 1), power_slack = 0, ...)
  if (r$status == "optimal") { show(r); cat(sprintf("  left for the grid: %.1f MW\n", left(r))); check_books(r, res, tier, slack = 0) }
  r
}
# By hand: a belt of 120 coal burns in 8 generators (600 MW), less a Miner Mk.1 at 250% (16.8) and 3 Water Extractors
coal <- net(3, list("Coal" = c(0, 1, 0)))
check("a normal coal node leaves 523.2 MW at Tier 3", abs(left(coal) - (600 - 16.7888 - 60)) < 0.01)
# By hand: 600 coal burns in 40 generators (3000 MW), less 1 Miner Mk.3 and 15 Water Extractors
check("and 2,548.9 MW at Tier 8, without alternates", abs(left(net(8, list("Coal" = c(0, 1, 0)), locked_recipes = alts)) - (3000 - 151.0988 - 300)) < 0.01)
# By hand: 300 oil makes 200 fuel in 5 refineries and burns in 10 generators (2500 MW)
oil <- net(5, list("Crude Oil" = c(0, 1, 0)), locked_recipes = alts)
check("a normal oil node leaves 2,215.7 MW without alternates", abs(left(oil) - (2500 - 134.31 - 150)) < 0.01)
oil_alt <- net(5, list("Crude Oil" = c(0, 1, 0)))
check("alternates make more of it", left(oil_alt) > left(oil))
# By hand: a pure node at Tier 5 fills one Mk.1 pipe, the same 300 as a normal one
oil_pure <- net(5, list("Crude Oil" = c(0, 0, 1)), locked_recipes = alts)
check("a pure one is held to its pipe at Tier 5", abs(left(oil_pure) - left(oil)) < 0.01)
turbo <- net(6, list("Crude Oil" = c(0, 1, 0), "Coal" = c(0, 1, 0), "Sulfur" = c(0, 1, 0)))
check("coal and sulfur on top make more than each part alone", left(turbo) > left(oil_alt) + left(coal))
check("Water Extractors can be the limit",
      left(net(3, list("Coal" = c(0, 1, 0), "Water" = 1))) < left(coal) / 2)
check("iron alone makes none, and says so", grepl("cannot make more electricity", net(5, list("Iron Ore" = c(0, 1, 0)))$message))
nuke <- setNames(rep(list(c(0, 2, 0)), 12), setdiff(gd$raw_resources, "Water"))
kept <- net(8, nuke, allow_waste_storage = TRUE)
none <- net(8, nuke)
check("nothing the AWESOME Sink refuses is left without storage", !any(none$outputs$item %in% WASTE_ITEMS))
check("nuclear still pays its way at Tier 9", any(grepl("^Nuclear", net(9, nuke)$generators$name)))
check("storing waste never gives less", left(kept) >= left(none) - 0.01)

cat("\nPlastic and rubber beside the electricity\n")
beside <- function(targets, maximize = list("Electricity" = 1), res = list("Crude Oil" = c(0, 1, 0)), tier = 5, ...) {
  r <- solve_factory(gd, tier, res, targets, maximize, locked_recipes = alts, ...)
  show(r); check_books(r, res, tier)
  r
}
check("a normal oil node alone leaves 150 Polymer Resin", abs(made(oil, "Polymer Resin") - 150) < 0.01)
# By hand: that is 50 Plastic from 2.5 refineries (75 MW) and 50 water (8.33 MW)
pl <- beside(list("Plastic" = 50))
check("50 Plastic come out of the leftover resin, and 2,132.4 MW are left", abs(made(pl, POWER) - (left(oil) - 75 - 50 / 6)) < 0.01 && made(pl, "Polymer Resin") < 0.01)
# or 75 Rubber from 3.75 refineries (112.5 MW) and 150 water (25 MW)
ru <- beside(list("Rubber" = 75))
check("or 75 Rubber, and 2,078.2 MW", abs(made(ru, POWER) - (left(oil) - 112.5 - 25)) < 0.01)
more <- beside(list("Plastic" = 100))
check("more than the resin gives takes oil from the generators", more$power$generated_mw < pl$power$generated_mw - 100)
free <- beside(list(), list("Electricity" = 1, "Plastic" = 5))
check("a weight of 5 finds the 50 Plastic by itself", abs(made(free, "Plastic") - 50) < 0.01 && abs(made(free, POWER) - made(pl, POWER)) < 0.01)
fixed <- beside(list("Electricity" = 500, "Plastic" = 50), list(), NULL)
check("electricity can be an amount: 500 MW", abs(made(fixed, POWER) - 500) < 0.01)
check("too much of it says how much fits, in MW", grepl("Electricity 2215.7 MW|Electricity 221[0-5].. MW",
      solve_factory(gd, 5, list("Crude Oil" = c(0, 1, 0)), list("Electricity" = 5000), locked_recipes = alts)$message))
arrows <- pl$edges[pl$edges$item == POWER, ]
check("the map sends it from the generators to the output", nrow(arrows) > 0 && all(startsWith(arrows$from, "G_")) && all(arrows$to == "OUT_Electricity") &&
        abs(sum(arrows$rate) - made(pl, POWER)) < 0.01 && all(arrows$power) && grepl(" MW\"| OUT_Electricity", pl$mermaid, fixed = TRUE))

cat("\nGeothermal\n")
one_coal <- list("Coal" = c(0, 1, 0))
coal4 <- net(4, one_coal)
geo <- net(4, one_coal, geysers = c(1, 1, 1))
check("one geyser of each kind adds 700 MW", abs(left(geo) - left(coal4) - 700) < 0.01)
check("half of that when planning for peak", abs(left(net(4, one_coal, geysers = c(1, 1, 1), use_peak_power = TRUE)) - left(coal4) - 350) < 0.01)
check("none below Tier 4", abs(left(net(3, one_coal, geysers = c(1, 1, 1))) - left(coal)) < 0.01)
only <- solve_factory(gd, 6, list(), maximize = list("Electricity" = 1), power_slack = 0, geysers = c(9, 13, 9))   # no items, so no books to check
check("every geyser on the map alone gives 7,100 MW", abs(left(only) - 7100) < 0.01 && nrow(only$machines) == 0)
frames <- function(...) solve_factory(gd, 6, targets = list("Heavy Modular Frame" = 5), ...)
with_geo <- frames(geysers = c(0, 0, 1))
show(with_geo)
check("a factory burns less with a geyser", with_geo$power$consumed_mw < frames()$power$consumed_mw)
check("and uses no more than the one it has",
      abs(with_geo$generators$machines[with_geo$generators$gen_id == "gen_geo_pure"] - 1) < 1e-3)

cat("\nOil wells\n")
wells <- list("Crude Oil" = c(10, 12, 8, 8, 6, 4))   # every one on the map: 9,900 from nodes, 2,700 from wells
oil_in <- function(tier) {
  r <- solve_factory(gd, tier, wells, maximize = list("Electricity" = 1), power_slack = 0)
  check_books(r, wells, tier, slack = 0)
  r$inputs$rate_per_min[r$inputs$item == "Crude Oil"]
}
check("Tier 8 pumps all 12,600", abs(oil_in(8) - 12600) < 0.1)
check("Tier 7 only the 9,900 from nodes", abs(oil_in(7) - 9900) < 0.1)
w9 <- gd$recipes[gd$recipes$building == "Well Extractor", ]
map_mw <- sum(w9$power_mw[match(c("ext_nitrogen_impure", "ext_nitrogen_normal", "ext_nitrogen_pure", "ext_oilwell_impure",
                                  "ext_oilwell_normal", "ext_oilwell_pure"), w9$recipe_id)] * c(2, 7, 36, 8, 6, 4))
check("all wells on the map draw what their 9 pressurizers do", abs(map_mw - 9 * 503.66) < 0.1)

cat("\nElectricity path\n")
for (r in list(a, b, c1)) {
  gen <- r$nodes$id[r$nodes$type == "generator"]
  check("generators and what goes straight into them are marked",
        all(r$nodes$power[r$nodes$id %in% c(gen, r$edges$from[r$edges$to %in% gen])]) && all(r$edges$power[r$edges$to %in% gen]))
  asked <- r$edges[startsWith(r$edges$to, "OUT_"), ]
  check("what goes to an output is not", nrow(asked) > 0 && !any(asked$power))
}

cat("\nTiers: only what is unlocked gets used\n")
t4 <- solve_factory(gd, 4, targets = list("Motor" = 10))
show(t4)
tier_of <- function(r) gd$recipes$tier_unlocked[match(r$machines$recipe_id, gd$recipes$recipe_id)]
check("Tier 4 uses nothing above Tier 4", max(tier_of(t4)) <= 4)
check("no Manufacturer below Tier 6", all(gd$recipes$tier_unlocked[gd$recipes$building == "Manufacturer"] >= 6))
check("the Fuel Generator arrives at Tier 5", gd$generators$tier_unlocked[gd$generators$gen_id == "gen_fuel"] == 5)

cat(if (failed == 0) "\nAll passed\n" else sprintf("\n%d FAILED\n", failed))
if (failed > 0 && !interactive()) quit(status = 1)
