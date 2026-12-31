# api/tests/compare_page.R
# Checks that the page's solver (docs/solver.js) and solver.R give the same answers.
#   Rscript api/tests/compare_page.R         (from any folder; needs Node)
#   Rscript api/tests/compare_page.R 1 3     only the first third, to run parts side by side
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
api    <- if (length(script) == 1) dirname(dirname(normalizePath(script))) else "."  # by hand: from api/
source(file.path(api, "R", "solver.R"))
gd <- readRDS(file.path(api, "data", "game_data.rds"))

raw   <- setdiff(gd$raw_resources, "Water")
alts  <- gd$recipes$recipe_id[gd$recipes$is_alternate]
items <- gd$item_tiers[!gd$item_tiers$item %in% gd$raw_resources, ]
# The same nodes c(impure, normal, pure) for every raw resource unlocked at a tier
caps  <- function(tier, nodes) setNames(rep(list(nodes), length(raw)), raw)[
  gd$item_tiers$tier[match(raw, gd$item_tiers$item)] <= tier]

cases <- list()
add <- function(tier, targets = list(), maximize = list(), minimize = "power", resources = NULL,
                slack = 0.05, base = if (tier < 3) 500 else 0, waste = FALSE, peak = FALSE, locked = character(0), geysers = c(0, 0, 0)) {
  cases[[length(cases) + 1]] <<- list(tier = tier, targets = targets, maximize = maximize, minimize = minimize,
    resources = resources, power_slack = slack, base_power = base, allow_waste_storage = waste, use_peak_power = peak,
    locked_recipes = as.list(locked), geysers = geysers)
}
one <- function(item, value) setNames(list(value), item)
for (k in seq_len(nrow(items))) {   # every item: each goal once, tiers and settings varied
  it <- items$item[k]; t <- items$tier[k]; late <- if (k %% 2) t else 9
  add(t, one(it, 10), minimize = "power")
  add(late, one(it, 10), minimize = "inputs", peak = k %% 3 == 0, waste = k %% 4 == 0)
  add(late, maximize = one(it, 1), resources = caps(late, list(c(0, 1, 0), c(2, 0, 1), c(1, 1, 1))[[k %% 3 + 1]]), slack = 0.2)
  if (k %% 3 == 0) {   # water limited, and no alternates or half of them
    locked <- if (k %% 2) alts else alts[c(TRUE, FALSE)]
    add(9, maximize = one(it, 1), resources = c(caps(9, c(1, 1, 0)), Water = 2), locked = locked)
    add(late, one(it, 10), minimize = "inputs", locked = locked)
  }
}
bundle <- list("Heavy Modular Frame" = 10, "Motor" = 5)
add(6, bundle, resources = caps(6, c(0, 2, 0)))
add(6, one("Heavy Modular Frame", 10), maximize = one("Motor", 1), resources = caps(6, c(2, 1, 0)))
add(6, one("Heavy Modular Frame", 200), resources = caps(6, c(0, 1, 0)))   # does not fit
add(9, one("Ballistic Warp Drive", 50), resources = caps(9, c(1, 0, 0)))   # does not fit

# Most electricity: every tier with generators, all resources and single ones
power <- function(tier, resources, ...) add(tier, maximize = one("Electricity", 1), resources = resources, slack = 0, ...)
for (t in 3:9) {
  power(t, caps(t, c(0, 1, 0)))
  power(t, caps(t, c(2, 0, 1)), peak = TRUE, waste = TRUE)
  power(t, c(caps(t, c(1, 1, 0)), Water = 10), locked = if (t %% 2) alts else alts[c(TRUE, FALSE)])
  for (fuel in list("Coal", "Crude Oil", c("Coal", "Sulfur"), c("Crude Oil", "Coal", "Sulfur"), "Uranium", "Iron Ore")) {
    here <- caps(t, c(1, 2, 0))
    if (all(fuel %in% names(here))) power(t, here[fuel], waste = t %% 2 == 0)
  }
}

# Plastic and rubber beside the electricity, as amounts or by weight, and electricity as an amount
for (t in 5:9) for (locked in list(character(0), alts, alts[c(TRUE, FALSE)])) {
  oil <- caps(t, c(0, 2, 1))[c("Crude Oil", if (t %% 2) c("Coal", "Sulfur"))]
  add(t, list("Plastic" = 100, "Rubber" = 50), one("Electricity", 1), resources = oil, locked = locked)
  for (w in c(1, 5, 20)) add(t, maximize = list("Electricity" = 1, "Plastic" = w), resources = oil, locked = locked)
  add(t, one("Electricity", 5000), maximize = one("Rubber", 1), resources = oil, locked = locked)
}
for (t in 3:9) for (goal in c("power", "inputs")) add(t, one("Electricity", 750), minimize = goal, base = 100 * (t %% 2))
add(5, one("Electricity", 1e5), resources = caps(5, c(0, 1, 0)))   # does not fit

# Miners, belts and pipes differ by tier: pure nodes press hardest against them
for (t in 0:9) {
  for (item in c("Iron Plate", "Wire", if (t >= 2) "Reinforced Iron Plate")) add(t, maximize = one(item, 1), resources = caps(t, c(1, 1, 2)))
  add(t, one("Iron Rod", 500), minimize = if (t %% 2) "power" else "inputs", base = 500)
  if (t >= 3) power(t, caps(t, c(0, 0, 3)))
}

# Every node on the map (oil: nodes, then wells)
map <- list("Iron Ore" = c(39, 42, 46), "Copper Ore" = c(13, 29, 13), "Limestone" = c(15, 50, 29), "Coal" = c(15, 31, 16),
            "Caterium Ore" = c(0, 9, 8), "Raw Quartz" = c(3, 7, 7), "Sulfur" = c(6, 5, 5), "Bauxite" = c(5, 6, 6),
            "Uranium" = c(3, 2, 0), "SAM" = c(10, 6, 3), "Crude Oil" = c(10, 12, 8, 8, 6, 4), "Nitrogen Gas" = c(2, 7, 36))
for (t in 3:9) for (waste in c(FALSE, TRUE)) power(t, map[names(caps(t, 0))], waste = waste)
for (item in c("Motor", "Plastic", "Heavy Modular Frame", "Turbo Motor", "Nuclear Pasta", "Ballistic Warp Drive", "Plutonium Fuel Rod"))
  add(9, maximize = one(item, 1), resources = map)
add(8, one("Plastic", 1000), resources = list("Crude Oil" = c(0, 0, 0, 8, 6, 4)))   # wells alone

# Geothermal, for both kinds of plan, on its own, and below its tier (3)
for (t in 3:9) for (peak in c(FALSE, TRUE)) power(t, caps(t, c(1, 0, 1)), geysers = c(2, 1, 1), peak = peak)
power(6, list("Coal" = c(0, 0, 0)), geysers = c(9, 13, 9))
power(9, map, geysers = c(9, 13, 9))
for (goal in c("power", "inputs")) for (n in 1:3) add(5 + n, bundle, minimize = goal, geysers = replace(c(0, 0, 0), n, 3), peak = n == 2)
add(6, maximize = one("Motor", 1), resources = caps(6, c(0, 1, 0)), geysers = c(0, 2, 1))
add(6, one("Heavy Modular Frame", 200), resources = caps(6, c(0, 1, 0)), geysers = c(0, 0, 5))   # does not fit

args <- c("tier", "targets", "maximize", "minimize", "resources", "power_slack", "base_power",
          "allow_waste_storage", "use_peak_power", "locked_recipes", "geysers")
part <- as.integer(commandArgs(TRUE))
if (length(part) == 2) cases <- cases[seq_along(cases) %% part[2] == part[1] %% part[2]]
expected <- lapply(cases, function(case) {
  r <- do.call(solve_factory, c(list(game_data = gd), case[args[args %in% names(case)]]))
  if (r$status != "optimal") return(list(status = r$status, share = r$share_possible %||% -1))
  asked <- c(names(case$targets), names(case$maximize))
  rates <- r$outputs$rate_per_min[match(asked, r$outputs$item)]
  list(status = r$status, consumed = r$power$consumed_mw,
       ore = sum(r$inputs$rate_per_min[r$inputs$item != "Water"]),
       made = as.list(setNames(ifelse(is.na(rates), 0, rates), asked)))   # 0: asked for, but not worth making
})
named <- function(x) if (length(x) == 0) setNames(list(), character(0)) else x   # {} rather than []
cases <- lapply(cases, function(case) { case$targets <- named(case$targets); case$maximize <- named(case$maximize); case })

# And the recipes themselves, as every tier runs them
tiers <- lapply(0:9, function(t) {
  h <- at_tier(gd, t)
  list(recipes = h$recipes[, c("recipe_id", "speed", "power_mw", "power_mw_peak")], flows = h$recipe_io, belt = h$carries[["belt"]], pipe = h$carries[["pipe"]])
})

file <- tempfile(fileext = ".json")
write(jsonlite::toJSON(list(cases = cases, expected = expected, tiers = tiers), auto_unbox = TRUE, digits = NA, null = "null"), file)
status <- system2("node", shQuote(c(file.path(api, "tests", "compare_page.cjs"), file)))
if (status != 0 && !interactive()) quit(status = 1)
