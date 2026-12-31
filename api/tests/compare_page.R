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
items <- gd$item_tiers[!gd$item_tiers$item %in% c(gd$raw_resources, WASTE_ITEMS), ]
# The same nodes c(impure, normal, pure) for every raw resource unlocked at a tier
caps  <- function(tier, nodes) setNames(rep(list(nodes), length(raw)), raw)[
  gd$item_tiers$tier[match(raw, gd$item_tiers$item)] <= tier]

cases <- list()
add <- function(tier, targets = list(), maximize = list(), minimize = "power", resources = NULL,
                slack = 0.05, base = if (tier < 3) 500 else 0, waste = FALSE, peak = FALSE, locked = character(0)) {
  cases[[length(cases) + 1]] <<- list(tier = tier, targets = targets, maximize = maximize, minimize = minimize,
    resources = resources, power_slack = slack, base_power = base, allow_waste_storage = waste, use_peak_power = peak,
    locked_recipes = as.list(locked))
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

args <- c("tier", "targets", "maximize", "minimize", "resources", "power_slack", "base_power",
          "allow_waste_storage", "use_peak_power", "locked_recipes")
part <- as.integer(commandArgs(TRUE))
if (length(part) == 2) cases <- cases[seq_along(cases) %% part[2] == part[1] %% part[2]]
expected <- lapply(cases, function(case) {
  r <- do.call(solve_factory, c(list(game_data = gd), case[args[args %in% names(case)]]))
  if (r$status != "optimal") return(list(status = r$status, share = r$share_possible %||% -1))
  asked <- c(names(case$targets), names(case$maximize))
  list(status = r$status, consumed = r$power$consumed_mw,
       ore = sum(r$inputs$rate_per_min[r$inputs$item != "Water"]),
       made = as.list(setNames(r$outputs$rate_per_min, r$outputs$item)[asked]))
})
named <- function(x) if (length(x) == 0) setNames(list(), character(0)) else x   # {} rather than []
cases <- lapply(cases, function(case) { case$targets <- named(case$targets); case$maximize <- named(case$maximize); case })

file <- tempfile(fileext = ".json")
write(jsonlite::toJSON(list(cases = cases, expected = expected), auto_unbox = TRUE, digits = NA, null = "null"), file)
status <- system2("node", shQuote(c(file.path(api, "tests", "compare_page.cjs"), file)))
if (status != 0 && !interactive()) quit(status = 1)
