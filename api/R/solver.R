# api/R/solver.R
# Continuous LP (no integer variables): machine counts may be fractional, which
# in the game means underclocking the last machine.
library(ROI)
library(ROI.plugin.highs)
library(slam)

# The AWESOME Sink refuses these: Uranium Waste and all it turns into, except Plutonium Fuel Rods
WASTE_ITEMS <- c("Uranium Waste", "Non-Fissile Uranium", "Plutonium Pellet", "Encased Plutonium Cell",
                 "Plutonium Waste", "Ficsonium", "Ficsonium Fuel Rod")
FREE_INPUT  <- "Water"   # not counted as an input, and only capped when a cap is given
POWER       <- "Electricity"   # an output like any other, in MW: what the generators make less what the machines use
NODES       <- c("impure", "normal", "pure", "impure well", "normal well", "pure well")   # oil has both
ACTIVE_TOL  <- 1e-4   # anything smaller is solver noise
TIE_BREAKER <- 1e-6   # per MW: stops idle machines and wasted power on ties
POWER_EXPONENT <- 1.321929   # at half speed a machine draws 0.5 ^ this of its power

# What there is at a tier: its recipes and flows, and the best belt and pipe. A machine moves each
# item over one belt or pipe, so it gives no more than that line can carry. Miners and pumps stay at
# 250% and draw all of its power even then; other machines are slowed down and draw less.
at_tier <- function(game_data, tier) {
  unlocked <- game_data$lines[game_data$lines$tier_unlocked <= tier, ]
  carries  <- vapply(c(belt = "belt", pipe = "pipe"),
                     function(kind) max(0, unlocked$rate_per_min[unlocked$kind == kind]), numeric(1))
  fluids   <- game_data$item_tiers$item[game_data$item_tiers$fluid]
  line_of  <- function(item) ifelse(item %in% fluids, "pipe", "belt")

  recs <- game_data$recipes[game_data$recipes$tier_unlocked <= tier & game_data$recipes$tier_last >= tier, ]
  io   <- game_data$recipe_io[game_data$recipe_io$recipe_id %in% recs$recipe_id, ]
  at   <- factor(io$recipe_id, levels = recs$recipe_id)
  speed <- carries[line_of(io$item)] / abs(io$rate_per_min)
  tight <- vapply(split(seq_along(speed), at), function(k) k[which.min(speed[k])], integer(1))
  recs$speed         <- pmin(1, unname(speed[tight]))
  recs$limited_by    <- ifelse(recs$speed < 1, line_of(io$item[tight]), NA)
  draw               <- ifelse(recs$is_extraction, 1, recs$speed^POWER_EXPONENT)
  recs$power_mw      <- recs$power_mw * draw
  recs$power_mw_peak <- recs$power_mw_peak * draw
  io$rate_per_min    <- io$rate_per_min * recs$speed[as.integer(at)]
  list(recipes = recs, recipe_io = io, carries = carries, line_of = line_of)
}

# targets:   named list, per-minute amount to make of each item. Electricity counts as an item, in MW
# maximize:  named list, weight of each item to make as much of as possible
# minimize:  "power" (MW used) or "inputs" (raw resources per minute, water aside);
#            applies when nothing is maximized
# resources: named list, nodes you can use as c(impure, normal, pure) for each raw
#            resource, for Crude Oil optionally followed by wells (left out = none) and a number of extractors for Water (left out =
#            no limit), or NULL for no limits at all, which counts on normal nodes
# locked_recipes: ids of recipes not unlocked yet
# geysers:   c(impure, normal, pure) geysers with a Geothermal Generator. With
#            use_peak_power they count at their lowest output instead of the average
solve_factory <- function(game_data, tier = 9, resources = NULL, targets = list(),
                          maximize = list(), minimize = c("power", "inputs"),
                          power_slack = 0.05, base_power = 0,
                          allow_waste_storage = FALSE, use_peak_power = FALSE,
                          locked_recipes = character(0), geysers = c(0, 0, 0)) {
  minimize <- match.arg(minimize)

  here <- at_tier(game_data, tier)
  recs <- here$recipes[!here$recipes$recipe_id %in% unlist(locked_recipes), ]
  gens <- game_data$generators[game_data$generators$tier_unlocked <= tier, ]
  gens$most <- ifelse(is.na(gens$node), Inf, unlist(geysers)[match(gens$node, NODES)])
  gens <- gens[gens$most > 0, ]
  if (use_peak_power) {
    recs$power_mw <- recs$power_mw_peak
    gens$power_mw <- gens$power_mw_low
  }

  rec_io <- here$recipe_io[here$recipe_io$recipe_id %in% recs$recipe_id, ]
  gen_io <- game_data$generator_io[game_data$generator_io$gen_id %in% gens$gen_id, ]
  power  <- POWER %in% c(names(targets), names(maximize))   # does electricity count as an output?
  items  <- c(sort(unique(c(rec_io$item, gen_io$item))), if (power) POWER)
  if (!all(c(names(targets), names(maximize)) %in% items)) return(cannot_make())

  # --- Variables: x = machines per recipe, g = generators, y = net output per item,
  #     share = part of the targets that is met (fixed at 1 in a normal solve) ---
  n_x <- nrow(recs); n_g <- nrow(gens); n_y <- length(items)
  n_vars <- n_x + n_g + n_y + 1
  idx_x <- seq_len(n_x)
  idx_g <- n_x + seq_len(n_g)
  idx_y <- n_x + n_g + seq_len(n_y)
  idx_share <- n_vars

  # --- Mass balance per item: made - used - net output = 0 ---
  A_mass <- simple_triplet_matrix(
    i = c(match(rec_io$item, items), match(gen_io$item, items), if (power) rep(n_y, n_x + n_g), seq_len(n_y)),
    j = c(idx_x[match(rec_io$recipe_id, recs$recipe_id)],
          idx_g[match(gen_io$gen_id, gens$gen_id)], if (power) c(idx_x, idx_g), idx_y),
    v = c(rec_io$rate_per_min, gen_io$rate_per_min, if (power) c(-recs$power_mw, gens$power_mw), rep(-1, n_y)),
    nrow = n_y, ncol = n_vars
  )

  # --- Extraction: one machine per node, so the nodes given cap the machines ---
  ext    <- rec_io[rec_io$recipe_id %in% recs$recipe_id[recs$is_extraction], ]
  inputs <- ext[ext$item != FREE_INPUT, ]
  node   <- recs$node[match(ext$recipe_id, recs$recipe_id)]
  nodes  <- vapply(seq_len(nrow(ext)), function(k) {
    given <- unlist(resources[[ext$item[k]]])
    if (is.na(node[k])) return(given %||% Inf)
    if (is.null(resources)) return(if (node[k] == "normal") Inf else 0)
    at <- match(node[k], NODES)
    if (at > length(given)) 0 else given[at]
  }, numeric(1))

  # --- Targets: net output >= share * amount ---
  amounts <- unlist(targets) %||% numeric(0)
  n_t     <- length(amounts)
  A_tgt   <- simple_triplet_matrix(
    i = rep(seq_len(n_t), 2),
    j = c(idx_y[match(names(amounts), items)], rep(idx_share, n_t)),
    v = c(rep(1, n_t), -unname(amounts)),
    nrow = n_t, ncol = n_vars
  )

  # --- Power: generated + base >= (1 + slack) * consumed ---
  A_pwr <- simple_triplet_matrix(
    i = rep(1, n_x + n_g), j = c(idx_x, idx_g),
    v = c(-(1 + power_slack) * recs$power_mw, gens$power_mw),
    nrow = 1, ncol = n_vars
  )

  # --- Goal (the solver maximises, so anything minimised is negative) ---
  weights <- unlist(maximize)
  obj <- numeric(n_vars)
  obj[idx_x] <- -TIE_BREAKER * recs$power_mw
  obj[idx_g] <- -TIE_BREAKER * gens$power_mw
  if (length(weights) > 0) {
    obj[idx_y[match(names(weights), items)]] <- unname(weights)
  } else if (minimize == "power") {
    obj[idx_x] <- -recs$power_mw
  } else {
    j <- idx_x[match(inputs$recipe_id, recs$recipe_id)]
    obj[j] <- obj[j] - inputs$rate_per_min
  }

  # --- Nuclear waste may not pile up unless storage is allowed, past what was asked for ---
  ub <- rep(Inf, n_vars)
  ub[idx_x[match(ext$recipe_id, recs$recipe_id)]] <- nodes
  ub[idx_g] <- gens$most
  waste <- items[items %in% WASTE_ITEMS]
  if (!allow_waste_storage)
    ub[idx_y[match(waste, items)]] <- ifelse(waste %in% names(weights), Inf, ifelse(waste %in% names(amounts), amounts[waste], 0))

  solve_for <- function(objective, min_share) {
    lb <- rep(0, n_vars)
    lb[idx_share] <- min_share
    ub[idx_share] <- 1
    ROI_solve(OP(
      objective   = L_objective(objective),
      constraints = L_constraint(
        L   = rbind(A_mass, A_tgt, A_pwr),
        dir = c(rep("==", n_y), rep(">=", n_t), ">="),
        rhs = c(rep(0, n_y), rep(0, n_t), -base_power)
      ),
      bounds  = V_bound(li = seq_len(n_vars), ui = seq_len(n_vars), lb = lb, ub = ub),
      maximum = TRUE
    ), solver = "highs", control = list(time_limit = 5))   # seconds; a normal solve takes 0.1
  }

  sol <- solve_for(obj, min_share = 1)
  if (sol$status$code != 0) {
    if (n_t == 0) return(list(status = "failed", message = sol$status$msg$message))
    # The targets do not fit: find how much of them does
    best <- solve_for(replace(numeric(n_vars), idx_share, 1), min_share = 0)
    if (best$status$code != 0) return(list(status = "failed", message = best$status$msg$message))
    share <- floor(1000 * solution(best)[idx_share]) / 1000
    return(list(
      status = "infeasible",
      message = if (share > 0) {
        sprintf("Your resources and power only cover %.1f%% of the target: %s", 100 * share,
                paste(sprintf("%s %.1f%s", names(amounts), amounts * share, ifelse(names(amounts) == POWER, " MW", "/min")), collapse = ", "))
      } else {
        cannot_make()$message
      },
      share_possible = share
    ))
  }

  v <- solution(sol)
  recs$machines <- v[idx_x]
  gens$machines <- v[idx_g]
  used      <- data.frame(item = ext$item,
                          rate_per_min = ext$rate_per_min * recs$machines[match(ext$recipe_id, recs$recipe_id)])
  used      <- aggregate(rate_per_min ~ item, used, sum)   # impure, normal and pure together
  used      <- used[used$rate_per_min > ACTIVE_TOL, ]
  consumed  <- sum(recs$machines * recs$power_mw)
  generated <- sum(gens$machines * gens$power_mw)

  recs <- recs[recs$machines > ACTIVE_TOL, ]
  gens <- gens[gens$machines > ACTIVE_TOL, ]
  recs$mw <- recs$machines * recs$power_mw
  gens$mw <- gens$machines * gens$power_mw
  outs <- data.frame(item = items, rate_per_min = v[idx_y])
  outs <- outs[outs$rate_per_min > ACTIVE_TOL, ]
  if (n_t == 0 && !any(outs$item %in% names(weights)))
    return(if (identical(names(weights), POWER)) cannot_make("These nodes cannot make more electricity than their own machines use") else cannot_make())
  outs <- outs[order(!outs$item %in% c(names(amounts), names(weights)), -outs$rate_per_min), ]  # asked-for items first

  graph <- build_process_graph(recs, gens, outs, rec_io, gen_io, here)

  list(
    status = "optimal",
    power = list(
      consumed_mw         = round(consumed, 2),
      slack_pct           = 100 * power_slack,
      required_with_slack = round(consumed * (1 + power_slack), 2),
      generated_mw        = round(generated, 2),
      base_power_mw       = base_power,
      headroom_mw         = round(generated + base_power - consumed, 2)
    ),
    inputs  = data.frame(item = used$item, rate_per_min = round(used$rate_per_min, 4)),
    outputs = data.frame(item = outs$item, rate_per_min = round(outs$rate_per_min, 4)),
    machines = data.frame(
      recipe_id = recs$recipe_id, name = recs$name, building = recs$building,
      is_alternate = recs$is_alternate, machines = round(recs$machines, 4),
      mw_used = round(recs$mw, 2), limited_by = recs$limited_by
    ),
    generators = data.frame(
      gen_id = gens$gen_id, name = gens$name, machines = round(gens$machines, 4),
      mw_generated = round(gens$mw, 2)
    ),
    nodes   = graph$nodes,
    edges   = graph$edges,
    mermaid = graph$mermaid
  )
}

cannot_make <- function(why = "None of this can be made with these resources, power and recipes") {
  list(status = "infeasible", share_possible = 0, message = why)
}

# Turns an active solution into nodes, edges and a Mermaid flowchart. Each
# producer's flow of an item is shared across its consumers in proportion.
# With pool_nodes, an item with 3+ producers and 3+ consumers goes through one
# shared node, which avoids a tangle of crossing edges. An edge says how many belts
# or pipes it needs when one is not enough; here comes from at_tier().
build_process_graph <- function(recs, gens, outs, rec_io, gen_io, here, pool_nodes = TRUE) {
  safe_id <- function(x) gsub("[^A-Za-z0-9]", "_", x)
  num <- function(x) ifelse(x < 0.1, format(signif(x, 2), scientific = FALSE, trim = TRUE),
                            sprintf("%.1f", x))
  cnt <- function(x) sprintf("%.2f", x)

  nodes <- rbind(
    data.frame(
      id = sprintf("R_%s", safe_id(recs$recipe_id)),
      type = rep(c("recipe"), nrow(recs)), name = recs$name,
      label = sprintf("%s<br/>%sx %s (%s MW)", recs$name, cnt(recs$machines), recs$building, num(recs$mw))
    ),
    data.frame(
      id = sprintf("G_%s", safe_id(gens$gen_id)),
      type = rep("generator", nrow(gens)), name = gens$name,
      label = sprintf("%s<br/>%sx (+%s MW)", gens$name, cnt(gens$machines), num(gens$mw))
    ),
    data.frame(
      id = sprintf("OUT_%s", safe_id(outs$item)),
      type = rep("output", nrow(outs)), name = outs$item,
      label = sprintf("Output: %s<br/>%s%s", outs$item, num(outs$rate_per_min), ifelse(outs$item == POWER, " MW", "/min"))
    )
  )

  # Signed flow of every item through every active node
  r <- rec_io[rec_io$recipe_id %in% recs$recipe_id, ]
  g <- gen_io[gen_io$gen_id %in% gens$gen_id, ]
  sent <- if (POWER %in% outs$item) gens else gens[0, ]   # each generator's share of the electricity that goes out
  flows <- rbind(
    data.frame(id = sprintf("G_%s", safe_id(sent$gen_id)), item = rep(POWER, nrow(sent)),
               rate = sum(outs$rate_per_min[outs$item == POWER]) * sent$mw / sum(sent$mw)),
    data.frame(id = sprintf("R_%s", safe_id(r$recipe_id)), item = r$item,
               rate = r$rate_per_min * recs$machines[match(r$recipe_id, recs$recipe_id)]),
    data.frame(id = sprintf("G_%s", safe_id(g$gen_id)), item = g$item,
               rate = g$rate_per_min * gens$machines[match(g$gen_id, gens$gen_id)]),
    data.frame(id = sprintf("OUT_%s", safe_id(outs$item)), item = outs$item, rate = -outs$rate_per_min)
  )

  edges <- data.frame(from = character(0), to = character(0), item = character(0), rate = numeric(0))
  for (it in unique(flows$item)) {
    f    <- flows[flows$item == it, ]
    made <- f[f$rate > ACTIVE_TOL, ]
    used <- f[f$rate < -ACTIVE_TOL, ]
    if (nrow(made) == 0 || nrow(used) == 0) next
    if (pool_nodes && nrow(made) >= 3 && nrow(used) >= 3) {
      pool  <- paste0("POOL_", safe_id(it))
      nodes <- rbind(nodes, data.frame(id = pool, type = "pool", name = it, label = it))
      edges <- rbind(edges,
                     data.frame(from = made$id, to = pool, item = it, rate = made$rate),
                     data.frame(from = pool, to = used$id, item = it, rate = -used$rate))
    } else {
      share <- outer(made$rate, -used$rate) / sum(-used$rate)
      edges <- rbind(edges, data.frame(
        from = rep(made$id, times = nrow(used)), to = rep(used$id, each = nrow(made)),
        item = it, rate = as.vector(share)
      ))
    }
  }
  edges <- edges[edges$rate > ACTIVE_TOL, ]
  edges$line  <- ifelse(edges$item == POWER, NA, here$line_of(edges$item))
  edges$lines <- ifelse(edges$item == POWER, 1, pmax(1, ceiling(edges$rate / unname(here$carries[edges$line]) - 1e-3)))

  # The electricity path: generators, what they give, and everything whose output ends up in one
  path <- nodes$id[nodes$type == "generator" | (nodes$type == "output" & nodes$name == POWER)]
  repeat {
    more <- setdiff(edges$from[edges$to %in% path], path)
    if (length(more) == 0) break
    path <- c(path, more)
  }
  nodes$power <- nodes$id %in% path
  edges$power <- edges$to %in% path
  feeds <- nodes$id[nodes$power & nodes$type != "generator"]
  green <- if (length(path) > 0) c(
    "  classDef power fill:#277a43,stroke:#277a43,color:#ffffff",
    "  classDef feeds stroke:#3fa45f,stroke-width:4px",
    sprintf("  class %s power", paste(nodes$id[nodes$type == "generator"], collapse = ",")),
    if (length(feeds) > 0) c(
      sprintf("  class %s feeds", paste(feeds, collapse = ",")),
      sprintf("  linkStyle %s stroke:#3fa45f,stroke-width:3px", paste(which(edges$power) - 1, collapse = ","))
    )
  )

  shape <- list(recipe = c('["', '"]'), generator = c('(["', '"])'),
                output = c('[["', '"]]'), pool = c('(("', '"))'))
  node_lines <- vapply(seq_len(nrow(nodes)), function(k) {
    s <- shape[[nodes$type[k]]]
    paste0("  ", nodes$id[k], s[1], gsub('"', "#quot;", nodes$label[k]), s[2])
  }, character(1))
  edge_lines <- sprintf('  %s -->|"%s%s%s"| %s', edges$from, num(edges$rate), ifelse(edges$item == POWER, " MW", paste0("/m ", edges$item)),
                        ifelse(edges$lines > 1, sprintf(" (%d %ss)", as.integer(edges$lines), edges$line), ""), edges$to)

  edges$rate <- round(edges$rate, 4)
  rownames(edges) <- rownames(nodes) <- NULL
  list(nodes = nodes, edges = edges,
       mermaid = paste(c("flowchart LR", node_lines, edge_lines, green), collapse = "\n"))
}

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b
