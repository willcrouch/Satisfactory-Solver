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
check_books <- function(r, resources, slack = 0.05) {
  m <- merge(gd$recipe_io, r$machines[, c("recipe_id", "machines")])
  g <- merge(gd$generator_io, r$generators[, c("gen_id", "machines")])
  net <- tapply(c(m$rate_per_min * m$machines, g$rate_per_min * g$machines), c(m$item, g$item), sum)
  out <- setNames(r$outputs$rate_per_min, r$outputs$item)[names(net)]
  out[is.na(out)] <- 0
  check("every item balances: made - used = net output", max(abs(net - out)) < 0.1)

  # One machine per node: never more extractors of a kind than nodes of that kind
  e <- merge(r$machines, gd$recipes[gd$recipes$is_extraction, c("recipe_id", "node")])
  e <- merge(e, gd$recipe_io)
  if (!is.null(resources)) {
    have <- mapply(function(item, node) {
      if (is.na(node)) resources[[item]] %||% Inf else (resources[[item]] %||% c(0, 0, 0))[match(node, NODES)]
    }, e$item, e$node)
    check("no more extractors than nodes", all(e$machines <= have + 1e-3))
  } else {
    check("without limits it counts on normal nodes", all(is.na(e$node) | e$node == "normal"))
  }

  p <- r$power
  check("power covers consumption plus headroom",
        p$generated_mw + p$base_power_mw >= p$consumed_mw * (1 + slack) - 0.05)
  check("the map's edges deliver what the recipes use",
        abs(sum(r$edges$rate[!startsWith(r$edges$from, "POOL_")]) -
              sum(pmax(c(m$rate_per_min * m$machines, g$rate_per_min * g$machines), 0))) < 0.5)
}

show <- function(r) {
  p <- r$power
  cat(sprintf("  %s | %.1f MW used, %.1f MW made\n", r$status, p$consumed_mw, p$generated_mw))
  cat("  out:", paste(sprintf("%s %.2f/m", r$outputs$item, r$outputs$rate_per_min), collapse = ", "), "\n")
}

cat("Test A: Tier 3 Cast Screw + Coal\n")
nodes <- function(per_min, rate = 600) c(0, per_min / rate, 0)   # as normal nodes
res <- list("Iron Ore" = nodes(120), "Coal" = nodes(30))
a <- solve_factory(gd, 3, res, maximize = list("Reinforced Iron Plate" = 1))
show(a)
check_books(a, res)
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
res <- list("Iron Ore" = nodes(1200), "Copper Ore" = nodes(300), "Limestone" = nodes(600),
            "Coal" = nodes(600), "Crude Oil" = nodes(300, 300))
b <- solve_factory(gd, 6, res, maximize = list("Heavy Modular Frame" = 1))
res_b <- res
show(b)
check_books(b, res)
check("makes Heavy Modular Frame", made(b, "Heavy Modular Frame") > 0)
check("fuel generators run", any(grepl("^Fuel Generator", b$generators$name)))

cat("\nTest C: Tier 8 nuclear waste guard\n")
res <- setNames(rep(list(c(0, 8, 0)), 12), setdiff(gd$raw_resources, "Water"))
res[["Nitrogen Gas"]] <- c(0, 0, 16)
res[["Uranium"]] <- nodes(200)
res[c("Coal", "Crude Oil")] <- NULL   # nothing else to burn, so the power has to be nuclear
c1 <- solve_factory(gd, 8, res, maximize = list("Computer" = 1, "Iron Plate" = 0.01))
show(c1)
check_books(c1, res)
check("a nuclear plant runs", any(grepl("^Nuclear", c1$generators$name)))
check("Uranium Waste net output is 0", made(c1, "Uranium Waste") == 0)
check("Plutonium Waste net output is 0", made(c1, "Plutonium Waste") == 0)

ore <- function(r) sum(r$inputs$rate_per_min[r$inputs$item != "Water"])
hmf <- list("Heavy Modular Frame" = 200)

cat("\nGoal 1: 200 Heavy Modular Frames, least electricity, then least inputs\n")
p <- solve_factory(gd, 6, targets = hmf, minimize = "power")
i <- solve_factory(gd, 6, targets = hmf, minimize = "inputs")
for (r in list(p, i)) {
  show(r)
  cat(sprintf("  raw inputs %.0f/m (water aside)\n", ore(r)))
  check_books(r, NULL)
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
check_books(m, res_b)
check("holds the 10 frames", made(m, "Heavy Modular Frame") >= 10 - 0.01)
check("makes Motors as well", made(m, "Motor") > 1)

cat("\nNodes: 2 impure and 6 normal iron nodes are at most 8 miners\n")
res <- list("Iron Ore" = c(2, 6, 0), "Coal" = c(0, 0, 2), "Limestone" = c(0, 2, 0))
w <- solve_factory(gd, 4, res, maximize = list("Modular Frame" = 1))
show(w)
check_books(w, res)
miners <- w$machines[grepl("Iron Ore", w$machines$name), ]
for (k in seq_len(nrow(miners))) cat(sprintf("  %s: %.2f, %.1f MW\n", miners$name[k], miners$machines[k], miners$mw_used[k]))
check("all 8 iron nodes are used, one miner each", abs(sum(miners$machines) - 8) < 1e-3)
check("they give 4,200 a minute", abs(w$inputs$rate_per_min[w$inputs$item == "Iron Ore"] - 4200) < 0.1)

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
