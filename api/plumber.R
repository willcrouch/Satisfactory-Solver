# api/plumber.R
# To use it on your own PC, run api/run_local.R.
#
# This API has no login, so treat every caller as a stranger. It reads no files,
# database or credentials at request time. When hosted, keep it on 127.0.0.1
# behind an HTTPS proxy that limits requests per visitor.
library(plumber)
source("R/solver.R")

options(plumber.maxRequestSize = 20000)   # bytes; a full request is under 5,000

# /solve reads and checks the raw text itself; this keeps plumber from parsing it first
register_parser("raw_body", function(...) function(value, ...) NULL, regex = ".*")

# Websites whose pages may call this API, comma separated
ALLOWED_ORIGINS <- trimws(strsplit(Sys.getenv("CORS_ORIGIN", "https://willcrouch.github.io"), ",")[[1]])

GAME_DATA <- readRDS("data/game_data.rds")
ALTERNATES <- GAME_DATA$recipes$recipe_id[GAME_DATA$recipes$is_alternate]

# Stops with a readable message, which /solve returns as a 400
read_number <- function(body, field, default, lo, hi) {
  x <- body[[field]]
  if (is.null(x)) return(default)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < lo || x > hi)
    stop(sprintf("%s must be a number from %s to %s", field, lo, hi), call. = FALSE)
  x
}

read_amounts <- function(body, field, allowed) {
  x <- body[[field]]
  if (is.null(x) || length(x) == 0) return(list())
  if (!is.list(x) || is.null(names(x)))
    stop(sprintf("%s must be an object of name: number", field), call. = FALSE)
  if (anyDuplicated(names(x))) stop(sprintf("%s has a repeated name", field), call. = FALSE)
  unknown <- setdiff(names(x), allowed)
  if (length(unknown) > 0)
    stop(sprintf("Unknown name in %s: %s", field, unknown[1]), call. = FALSE)
  ok <- vapply(x, function(v) is.numeric(v) && length(v) == 1 && is.finite(v) && (v == 0 || (v >= 0.001 && v <= 1e6)), logical(1))
  if (!all(ok))
    stop(sprintf("%s: %s must be 0, or a number from 0.001 to 1000000", field, names(x)[!ok][1]), call. = FALSE)
  x
}

# {"Iron Ore": [impure, normal, pure], "Crude Oil": [the same, then wells], "Water": extractors}
read_nodes <- function(body) {
  x <- body[["resources"]]
  if (is.null(x) || length(x) == 0) return(list())
  if (!is.list(x) || is.null(names(x)) || anyDuplicated(names(x)) || !all(names(x) %in% GAME_DATA$raw_resources))
    stop("resources must be an object of raw resource names, each once", call. = FALSE)
  for (name in names(x)) {
    need <- if (name == FREE_INPUT) 1 else if (name == "Crude Oil") c(3, 6) else 3
    ok <- length(x[[name]]) %in% need &&
      all(vapply(x[[name]], function(v) is.numeric(v) && length(v) == 1 && is.finite(v) && v >= 0 && v <= 10000, logical(1)))
    if (!ok) stop(sprintf("resources: %s must be %s from 0 to 10000", name,
                          if (name == FREE_INPUT) "a number of extractors" else "[impure, normal, pure] nodes"), call. = FALSE)
  }
  x
}

# [impure, normal, pure]
read_geysers <- function(body) {
  x <- body[["geysers"]]
  if (is.null(x)) return(c(0, 0, 0))
  if (!is.list(x) || length(x) != 3 ||
      !all(vapply(x, function(v) is.numeric(v) && length(v) == 1 && is.finite(v) && v >= 0 && v <= 10000, logical(1))))
    stop("geysers must be [impure, normal, pure] from 0 to 10000", call. = FALSE)
  as.numeric(unlist(x))
}

read_solve_request <- function(text) {
  body <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(body) || is.null(names(body))) stop("The request body must be a JSON object", call. = FALSE)

  tier       <- read_number(body, "tier", 9, 0, 9)
  base_power <- read_number(body, "base_power", 0, 0, 1e6)
  max_power  <- isTRUE(body[["max_power"]])
  first_gen  <- min(GAME_DATA$generators$tier_unlocked[is.na(GAME_DATA$generators$node)])   # geysers aside
  if (max_power && tier < first_gen)
    stop(sprintf("Tier %s has no automated generators. They start at Tier %s", tier, first_gen), call. = FALSE)
  if (base_power == 0 && tier < first_gen)
    stop(sprintf("Tier %s has no automated generators, so enter your baseline grid power", tier), call. = FALSE)

  above_zero <- function(x) x[vapply(x, function(v) v > 0, logical(1))]
  targets    <- above_zero(read_amounts(body, "targets", GAME_DATA$item_tiers$item))
  maximize   <- above_zero(read_amounts(body, "maximize", GAME_DATA$item_tiers$item))
  wanted     <- c(names(targets), names(maximize))
  if (max_power && length(wanted) > 0) stop("Use max_power on its own, without targets or maximize", call. = FALSE)
  if (!max_power && length(wanted) == 0) stop("Set a target amount or pick an item to maximize", call. = FALSE)
  unlock <- GAME_DATA$item_tiers$tier[match(wanted, GAME_DATA$item_tiers$item)]
  if (any(unlock > tier))
    stop(sprintf("%s needs Tier %s", wanted[unlock > tier][1], unlock[unlock > tier][1]), call. = FALSE)

  minimize <- body[["minimize"]]
  if (max_power || length(maximize) > 0) {
    if (!is.null(minimize)) stop("Use only one of maximize, minimize and max_power", call. = FALSE)
  } else if (!is.null(minimize) && !(identical(minimize, "power") || identical(minimize, "inputs"))) {
    stop('minimize must be "power" or "inputs"', call. = FALSE)
  }

  resources <- read_nodes(body)
  geysers   <- read_geysers(body)
  if (length(resources) == 0) {
    if (length(maximize) > 0 || (max_power && sum(geysers) == 0))
      stop("Maximizing needs at least one resource node", call. = FALSE)
    if (!max_power) resources <- NULL   # targets only: no caps, the answer is what they need
  }

  locked <- body[["locked_recipes"]]
  if (!is.null(locked) && (!is.list(locked) || !all(vapply(locked, function(x) is.character(x) && x %in% ALTERNATES, logical(1)))))
    stop("locked_recipes must be a list of alternate recipe ids", call. = FALSE)

  list(
    tier                = tier,
    resources           = resources,
    targets             = targets,
    maximize            = maximize,
    minimize            = minimize %||% "power",
    power_slack         = read_number(body, "power_slack", 0.05, 0, 10),
    base_power          = base_power,
    allow_waste_storage = isTRUE(body[["allow_waste_storage"]]),
    use_peak_power      = isTRUE(body[["use_peak_power"]]),
    locked_recipes      = unlist(locked),
    max_power           = max_power,
    geysers             = geysers
  )
}

#* @plumber
function(pr) {
  pr_set_docs(pr, FALSE)
}

#* @filter cors
function(req, res) {
  res$setHeader("Vary", "Origin")
  res$setHeader("X-Content-Type-Options", "nosniff")
  if (isTRUE(req$HTTP_ORIGIN %in% ALLOWED_ORIGINS))
    res$setHeader("Access-Control-Allow-Origin", req$HTTP_ORIGIN)
  if (req$REQUEST_METHOD == "OPTIONS") {
    res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
    res$setHeader("Access-Control-Allow-Headers", "Content-Type")
    return(list())
  }
  plumber::forward()
}

#* @get /health
#* @serializer unboxedJSON
function() {
  list(status = "ok", recipes_loaded = nrow(GAME_DATA$recipes))
}

#* Return raw resources and producible items (with min tier) for frontend dropdowns
#* @get /metadata
#* @serializer unboxedJSON
function() {
  list(
    raw_resources = GAME_DATA$raw_resources,
    items         = GAME_DATA$item_tiers,
    recipe_count  = nrow(GAME_DATA$recipes),
    alt_count     = sum(GAME_DATA$recipes$is_alternate)
  )
}

#* @post /solve
#* @parser raw_body
#* @serializer unboxedJSON
function(req, res) {
  args <- tryCatch(read_solve_request(req$postBody), error = function(e) e)
  if (inherits(args, "error")) {
    res$status <- 400
    return(list(status = "error", message = conditionMessage(args)))
  }
  do.call(solve_factory, c(list(game_data = GAME_DATA), args))
}
