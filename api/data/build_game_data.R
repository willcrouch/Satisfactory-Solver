# api/data/build_game_data.R
# Rscript api/data/build_game_data.R   (works from any folder)
library(jsonlite)
library(dplyr)
library(stringr)

# --- 1. Read UTF-16LE (or UTF-8) en-US.json safely ---
read_satisfactory_docs <- function(path) {
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  # Detect UTF-16LE BOM (FF FE)
  if (length(raw_bytes) >= 2 && raw_bytes[1] == as.raw(0xFF) && raw_bytes[2] == as.raw(0xFE)) {
    txt <- iconv(list(raw_bytes[-c(1, 2)]), from = "UTF-16LE", to = "UTF-8")
  } else {
    txt <- rawToChar(raw_bytes)
  }
  fromJSON(txt, simplifyVector = FALSE)
}

# Helper to pull all Classes from matching NativeClass regex
extract_classes <- function(docs, native_pattern) {
  out <- list()
  for (section in docs) {
    if (!is.null(section$NativeClass) && grepl(native_pattern, section$NativeClass)) {
      out <- c(out, section$Classes)
    }
  }
  out
}

# Helper to parse Unreal "(ItemClass='...Foo.Desc_Bar_C',Amount=10)" strings
parse_io_string <- function(io_str) {
  if (is.null(io_str) || !nzchar(io_str)) {
    return(data.frame(item_class = character(0), amount = numeric(0), stringsAsFactors = FALSE))
  }
  m <- str_match_all(io_str, "\\.([A-Za-z0-9_]+_C)[^,]*,Amount=([0-9]+)")[[1]]
  if (nrow(m) == 0) {
    return(data.frame(item_class = character(0), amount = numeric(0), stringsAsFactors = FALSE))
  }
  data.frame(
    item_class = m[, 2],
    amount     = as.numeric(m[, 3]),
    stringsAsFactors = FALSE
  )
}

build_game_data <- function(docs_path = "data/en-US.json", out_rds = "data/game_data.rds",
                            out_json = "../docs/game_data.json") {
  docs <- read_satisfactory_docs(docs_path)

  # --- 2. Items lookup (display name + solid/liquid/gas form) ---
  item_classes <- extract_classes(
    docs,
    "FGItemDescriptor|FGResourceDescriptor|FGItemDescriptorNuclearFuel|FGItemDescriptorBiomass|FGConsumableDescriptor|FGAmmoType|FGPowerShardDescriptor|FGEquipmentDescriptor"
  )
  items_df <- bind_rows(lapply(item_classes, function(x) {
    data.frame(
      item_class = x$ClassName %||% NA_character_,
      item_name  = x$mDisplayName %||% x$ClassName %||% NA_character_,
      form       = x$mForm %||% "RF_SOLID",
      stringsAsFactors = FALSE
    )
  })) %>%
    filter(!is.na(item_class)) %>%
    distinct(item_class, .keep_all = TRUE)

  # --- 3. Automated Production Buildings & Base Power ---
  # Whitelist excludes Build Gun, Craft Bench, and Equipment Workshop
  building_tiers <- c(
    "Build_SmelterMk1_C"       = 0,
    "Build_ConstructorMk1_C"   = 0,
    "Build_AssemblerMk1_C"     = 2,
    "Build_FoundryMk1_C"       = 3,
    "Build_OilRefinery_C"      = 5,
    "Build_Packager_C"         = 5,
    "Build_ManufacturerMk1_C"  = 6,
    "Build_Blender_C"          = 7,
    "Build_HadronCollider_C"   = 8,
    "Build_Converter_C"        = 9,
    "Build_QuantumEncoder_C"   = 9
  )

  # Only these draw variable power. Every other recipe still carries a
  # mVariablePowerConsumptionFactor (usually 1), which the game ignores.
  variable_power_buildings <- c("Build_HadronCollider_C", "Build_Converter_C", "Build_QuantumEncoder_C")

  bldg_classes <- extract_classes(docs, "FGBuildableManufacturer")
  bldg_df <- bind_rows(lapply(bldg_classes, function(x) {
    data.frame(
      bldg_class = x$ClassName %||% NA_character_,
      bldg_name  = x$mDisplayName %||% NA_character_,
      base_mw    = as.numeric(x$mPowerConsumption %||% 0),
      stringsAsFactors = FALSE
    )
  })) %>%
    filter(bldg_class %in% names(building_tiers)) %>%
    mutate(bldg_tier = unname(building_tiers[bldg_class]))

  # --- 4. Schematic Tier Mapping (Milestones) ---
  schem_classes <- extract_classes(docs, "FGSchematic")
  recipe_tier_map <- list()

  for (sc in schem_classes) {
    sc_type <- sc$mType %||% ""
    tier <- suppressWarnings(as.numeric(sc$mTechTier %||% 0))
    if (is.na(tier)) tier <- 0

    # Only trust mTechTier directly for Milestones & Onboarding
    # (Alternates & MAM nodes get their true tier from the propagation loop below)
    if (!(sc_type %in% c("EST_Milestone", "EST_Tutorial"))) next
    if (is.null(sc$mUnlocks)) next

    for (u in sc$mUnlocks) {
      if (!is.null(u$mRecipes) && nzchar(u$mRecipes)) {
        recs_found <- str_match_all(u$mRecipes, "\\.([A-Za-z0-9_]+_C)")[[1]]
        if (nrow(recs_found) > 0) {
          for (rc in recs_found[, 2]) {
            prev <- recipe_tier_map[[rc]]
            recipe_tier_map[[rc]] <- if (is.null(prev)) tier else min(prev, tier)
          }
        }
      }
    }
  }

  # --- 5. Parse All Automated Recipes (FGRecipe) ---
  rec_classes <- extract_classes(docs, "FGRecipe")
  rec_rows <- list()
  io_rows  <- list()

  for (r in rec_classes) {
    cls  <- r$ClassName %||% ""
    name <- r$mDisplayName %||% cls
    prod_in <- r$mProducedIn %||% ""

    # Skip seasonal FICSMAS / holiday recipes
    if (grepl("XMas|FICSMAS|Event_|Fireworks|Snowball|CandyCane", cls, ignore.case = TRUE)) next

    # Match to our whitelisted automated factory buildings
    b_matches <- str_match_all(prod_in, "\\.([A-Za-z0-9_]+_C)")[[1]]
    if (nrow(b_matches) == 0) next
    valid_b <- intersect(b_matches[, 2], bldg_df$bldg_class)
    if (length(valid_b) == 0) next
    b_cls <- valid_b[1]
    b_row <- bldg_df[bldg_df$bldg_class == b_cls, ][1, ]

    # Note: Coffee Stain spells this "mManufactoringDuration" (with an "o")
    dur <- as.numeric(r$mManufactoringDuration %||% 0)
    if (is.na(dur) || dur <= 0) next

    # Variable power (Particle Accelerator, Converter, Quantum Encoder)
    vp_const  <- as.numeric(r$mVariablePowerConsumptionConstant %||% 0)
    vp_factor <- as.numeric(r$mVariablePowerConsumptionFactor %||% 0)
    if (b_cls %in% variable_power_buildings && !is.na(vp_factor) && vp_factor > 0) {
      mw_avg  <- vp_const + 0.5 * vp_factor
      mw_peak <- vp_const + vp_factor
    } else {
      mw_avg  <- b_row$base_mw
      mw_peak <- b_row$base_mw
    }

    is_alt <- grepl("^Recipe_Alternate", cls) || grepl("^Alternate:", name)
    clean_name <- sub("^Alternate:\\s*", "", name)
    if (is_alt) clean_name <- paste0(clean_name, " (Alt)")

    ing <- parse_io_string(r$mIngredients)
    prd <- parse_io_string(r$mProduct)
    # No ingredients is legitimate: the Converter makes Excited Photonic Matter from power alone
    if (nrow(prd) == 0) next

    # Join item names & divide liquid/gas amounts by 1000
    format_io <- function(df, sign_mult) {
      df %>%
        left_join(items_df, by = "item_class") %>%
        mutate(
          item_name    = coalesce(item_name, item_class),
          scale        = ifelse(form %in% c("RF_LIQUID", "RF_GAS"), 1000, 1),
          rate_per_min = sign_mult * (amount / scale) * (60 / dur),
          recipe_id    = cls
        ) %>%
        select(recipe_id, item = item_name, rate_per_min)
    }

    io_combined <- bind_rows(format_io(ing, -1), format_io(prd, 1)) %>%
      group_by(recipe_id, item) %>%
      summarise(rate_per_min = sum(rate_per_min), .groups = "drop")

    schem_tier <- recipe_tier_map[[cls]] %||% 0

    rec_rows[[length(rec_rows) + 1]] <- data.frame(
      recipe_id     = cls,
      name          = clean_name,
      building      = b_row$bldg_name,
      tier_unlocked = max(schem_tier, b_row$bldg_tier),
      is_alternate  = is_alt,
      is_extraction = FALSE,
      power_mw      = mw_avg,
      power_mw_peak = mw_peak,
      stringsAsFactors = FALSE
    )
    io_rows[[length(io_rows) + 1]] <- io_combined
  }

  recipes_df   <- bind_rows(rec_rows)
  recipe_io_df <- bind_rows(io_rows)

  # --- 6. Miners, Belts and Pipes: speeds and unlock tiers from the game file ---
  num     <- function(x, field) vapply(x, function(b) as.numeric(b[[field]]), numeric(1))
  read_builds <- function(native, class_pattern) {
    x   <- Filter(function(b) grepl(class_pattern, b$ClassName), extract_classes(docs, native))
    cls <- vapply(x, `[[`, "", "ClassName")
    x[order(unlist(recipe_tier_map[sub("^Build_", "Recipe_", cls)]))]
  }
  about <- function(x) tibble(
    name          = vapply(x, `[[`, "", "mDisplayName"),
    mark          = tolower(str_extract(vapply(x, `[[`, "", "ClassName"), "Mk\\d")),
    tier_unlocked = unname(unlist(recipe_tier_map[sub("^Build_", "Recipe_", vapply(x, `[[`, "", "ClassName"))]))
  )
  belts  <- read_builds("FGBuildableConveyorBelt'", "^Build_ConveyorBeltMk\\d_C$")
  pipes  <- read_builds("FGBuildablePipeline'", "^Build_Pipeline(MK\\d)?_C$")
  miners <- read_builds("FGBuildableResourceExtractor'", "^Build_MinerMk\\d_C$")
  lines_df <- bind_rows(
    about(belts) %>% mutate(kind = "belt", rate_per_min = num(belts, "mSpeed") / 2),        # items a minute
    about(pipes) %>% mutate(kind = "pipe", rate_per_min = num(pipes, "mFlowLimit") * 60)    # cubic metres a minute
  ) %>% select(kind, name, tier_unlocked, rate_per_min)
  stopifnot(nrow(lines_df) == 8, length(miners) == 3)

  # --- 6b. Add All 13 Raw Resource Extractors ---
  # One recipe per kind of node, so the machine count is the number of nodes used. Ore has a set for each
  # miner, and a tier uses only the best one (tier_last). Rates are what the extractor digs: the solver
  # holds them to what one belt or pipe of the tier carries.
  # Ore, oil and nitrogen run at 250% clock speed, where a machine draws 2.5^1.321929 times its normal
  # power (Oil Extractor 40 MW).
  # Well extractors draw nothing themselves. Their well's pressurizer (150 MW) is spread over what
  # the map's wells give at 250%: 12,000/min from 6 nitrogen wells, 2,700/min from 3 oil wells
  # (satisfactory.wiki.gg/wiki/Resource_Well). Water Extractors run at 100%.
  at_250  <- 2.5^1.321929
  well_mw <- 150 * at_250 * c("Nitrogen Gas" = 6 / 12000, "Crude Oil" = 3 / 2700)   # per unit a minute
  miner_nodes <- about(miners) %>%
    mutate(
      tier_last = lead(tier_unlocked, default = 10) - 1,
      normal    = 2.5 * 60 / num(miners, "mExtractCycleTime") * num(miners, "mItemsPerCycle"),
      power_mw  = num(miners, "mPowerConsumption") * at_250
    ) %>%
    cross_join(tibble(node = c("impure", "normal", "pure"), richness = c(0.5, 1, 2))) %>%
    transmute(kind = "Miner", building = name, mark, node, rate_per_min = normal * richness, power_mw,
              tier_from = tier_unlocked, tier_last)
  extractors <- tribble(
    ~kind,             ~node,         ~rate_per_min, ~power_mw,
    "Oil Extractor",   "impure",      150,           40 * at_250,
    "Oil Extractor",   "normal",      300,           40 * at_250,
    "Oil Extractor",   "pure",        600,           40 * at_250,
    "Well Extractor",  "impure",      75,            NA,
    "Well Extractor",  "normal",      150,           NA,
    "Well Extractor",  "pure",        300,           NA,
    "Water Extractor", NA_character_, 120,           20
  ) %>% mutate(building = kind, mark = NA_character_, tier_from = 0, tier_last = 9)
  raw_spec <- tribble(
    ~id,             ~item,          ~kind,             ~tier_unlocked,
    "ext_iron",      "Iron Ore",     "Miner",           0,
    "ext_copper",    "Copper Ore",   "Miner",           0,
    "ext_limestone", "Limestone",    "Miner",           0,
    "ext_coal",      "Coal",         "Miner",           3,
    "ext_caterium",  "Caterium Ore", "Miner",           1,
    "ext_quartz",    "Raw Quartz",   "Miner",           1,
    "ext_sulfur",    "Sulfur",       "Miner",           3,
    "ext_bauxite",   "Bauxite",      "Miner",           7,
    "ext_uranium",   "Uranium",      "Miner",           8,
    "ext_sam",       "SAM",          "Miner",           1,
    "ext_water",     "Water",        "Water Extractor", 3,
    "ext_oil",       "Crude Oil",    "Oil Extractor",   5,
    "ext_oilwell",   "Crude Oil",    "Well Extractor",  8,
    "ext_nitrogen",  "Nitrogen Gas", "Well Extractor",  8
  )
  ext_spec <- raw_spec %>%
    left_join(bind_rows(miner_nodes, extractors), by = "kind", relationship = "many-to-many") %>%
    mutate(tier_unlocked = pmax(tier_unlocked, tier_from)) %>%
    filter(tier_unlocked <= tier_last) %>%
    mutate(
      recipe_id = paste0(id, ifelse(is.na(node), "", paste0("_", node)), ifelse(is.na(mark), "", paste0("_", mark))),
      power_mw  = ifelse(kind == "Well Extractor", rate_per_min * well_mw[item], power_mw),
      name      = ifelse(is.na(node), item, sprintf("%s, %s %s", item, node, ifelse(id == "ext_oilwell", "well", "node"))),
      node      = ifelse(id == "ext_oilwell", paste(node, "well"), node)   # counted apart from oil nodes
    )

  ext_recipes <- ext_spec %>%
    transmute(
      recipe_id, name, building, tier_unlocked, tier_last,
      is_alternate = FALSE, is_extraction = TRUE,
      power_mw, power_mw_peak = power_mw, node
    )
  ext_io <- ext_spec %>% select(recipe_id, item, rate_per_min)

  recipes_df   <- bind_rows(ext_recipes, mutate(recipes_df, tier_last = 9))
  recipe_io_df <- bind_rows(ext_io, recipe_io_df)

  # --- 7. All Automated Power Generators (Satisfactory 1.0+ Rates) ---
  generators_df <- tribble(
    ~gen_id,           ~name,                                ~tier_unlocked, ~power_mw,
    "gen_coal",        "Coal Generator (Coal)",              3,              75,
    "gen_comp_coal",   "Coal Generator (Compacted Coal)",    3,              75,
    "gen_pet_coke",    "Coal Generator (Petroleum Coke)",    5,              75,
    "gen_fuel",        "Fuel Generator (Fuel)",              5,              250,
    "gen_turbofuel",   "Fuel Generator (Turbofuel)",         5,              250,
    "gen_rocketfuel",  "Fuel Generator (Rocket Fuel)",       8,              250,
    "gen_ionizedfuel", "Fuel Generator (Ionized Fuel)",      9,              250,
    "gen_nuke_u",      "Nuclear Power Plant (Uranium)",      8,              2500,
    "gen_nuke_pu",     "Nuclear Power Plant (Plutonium)",    8,              2500,
    "gen_nuke_fi",     "Nuclear Power Plant (Ficsonium)",    9,              2500
  ) %>% mutate(power_mw_low = power_mw, node = NA_character_)

  # Geothermal burns nothing: one generator per geyser. Its output swings between half and one and a half
  # times the average. MAM research (Caterium) that costs Motors, so Tier 4 at the earliest.
  generators_df <- bind_rows(generators_df, tibble(
    node          = c("impure", "normal", "pure"),
    gen_id        = paste0("gen_geo_", node),
    name          = sprintf("Geothermal Generator (%s geyser)", node),
    tier_unlocked = 4,
    power_mw      = c(100, 200, 400),
    power_mw_low  = power_mw / 2
  ))

  generator_io_df <- tribble(
    ~gen_id,           ~item,                 ~rate_per_min,
    "gen_coal",        "Coal",                -15,
    "gen_coal",        "Water",               -45,
    "gen_comp_coal",   "Compacted Coal",      -50 / 7,
    "gen_comp_coal",   "Water",               -45,
    "gen_pet_coke",    "Petroleum Coke",      -25,
    "gen_pet_coke",    "Water",               -45,
    "gen_fuel",        "Fuel",                -20,
    "gen_turbofuel",   "Turbofuel",           -7.5,
    "gen_rocketfuel",  "Rocket Fuel",         -25 / 6,
    "gen_ionizedfuel", "Ionized Fuel",        -3,
    "gen_nuke_u",      "Uranium Fuel Rod",    -0.2,
    "gen_nuke_u",      "Water",               -240,
    "gen_nuke_u",      "Uranium Waste",        10,
    "gen_nuke_pu",     "Plutonium Fuel Rod",  -0.1,
    "gen_nuke_pu",     "Water",               -240,
    "gen_nuke_pu",     "Plutonium Waste",      1,
    "gen_nuke_fi",     "Ficsonium Fuel Rod",  -1,
    "gen_nuke_fi",     "Water",               -240
  )

  # --- 8. Propagate True Minimum Unlock Tiers (Fixes Alternates & MAM Chains) ---
  # Generators take part because their waste feeds the reprocessing recipes
  prop_steps <- bind_rows(
    recipes_df    %>% select(id = recipe_id, tier_unlocked),
    generators_df %>% select(id = gen_id, tier_unlocked)
  )
  prop_io <- bind_rows(
    recipe_io_df    %>% select(id = recipe_id, item, rate_per_min),
    generator_io_df %>% select(id = gen_id, item, rate_per_min)
  )
  all_items <- unique(prop_io$item)
  item_tier <- setNames(rep(99, length(all_items)), all_items)

  # Seed raw extracted items
  for (k in seq_len(nrow(ext_spec))) {
    item_tier[ext_spec$item[k]] <- min(item_tier[ext_spec$item[k]], ext_spec$tier_unlocked[k])
  }

  # Fixed-point relaxation: item tier = min over producing recipes of max(recipe_tier, input_tiers)
  inputs_by_rec  <- split(prop_io$item[prop_io$rate_per_min < 0], prop_io$id[prop_io$rate_per_min < 0])
  outputs_by_rec <- split(prop_io$item[prop_io$rate_per_min > 0], prop_io$id[prop_io$rate_per_min > 0])

  repeat {
    changed <- FALSE
    for (k in seq_len(nrow(prop_steps))) {
      rid  <- prop_steps$id[k]
      rt   <- prop_steps$tier_unlocked[k]
      ins  <- inputs_by_rec[[rid]]
      outs <- outputs_by_rec[[rid]]
      req_tier <- if (length(ins) > 0) max(rt, item_tier[ins]) else rt
      if (req_tier < 99 && length(outs) > 0) {
        for (o in outs) {
          if (req_tier < item_tier[o]) {
            item_tier[o] <- req_tier
            changed <- TRUE
          }
        }
      }
    }
    if (!changed) break
  }

  # Stamp every recipe with its effective reachable tier & drop unproducible junk (e.g., Alien Remains/Leaves)
  recipes_df$tier_unlocked <- vapply(seq_len(nrow(recipes_df)), function(k) {
    rid <- recipes_df$recipe_id[k]
    ins <- inputs_by_rec[[rid]]
    if (length(ins) == 0) return(recipes_df$tier_unlocked[k])
    max(recipes_df$tier_unlocked[k], item_tier[ins])
  }, numeric(1))

  # Electricity can be asked for like an item, from the first generator that burns something
  item_tier["Electricity"] <- min(generators_df$tier_unlocked[is.na(generators_df$node)])

  recipes_df   <- recipes_df %>% filter(tier_unlocked <= 9)
  recipe_io_df <- recipe_io_df %>% filter(recipe_id %in% recipes_df$recipe_id)

  fluids <- items_df$item_name[items_df$form %in% c("RF_LIQUID", "RF_GAS")]
  game_data <- list(
    recipes      = as.data.frame(recipes_df),
    recipe_io    = as.data.frame(recipe_io_df),
    generators   = as.data.frame(generators_df),
    generator_io = as.data.frame(generator_io_df),
    item_tiers   = data.frame(
      item = names(item_tier[item_tier <= 9]),
      tier = unname(item_tier[item_tier <= 9]),
      stringsAsFactors = FALSE
    ) %>% mutate(fluid = item %in% fluids) %>% arrange(tier, item),
    lines        = as.data.frame(lines_df),
    raw_resources = unique(raw_spec$item)
  )

  saveRDS(game_data, out_rds)
  # The same tables for the page, which solves in the browser
  write(toJSON(game_data, dataframe = "rows", digits = NA), out_json)
  message(sprintf(
    "Saved %s | %d recipes (%d alternates) | %d items | %d generator profiles",
    out_rds,
    nrow(game_data$recipes),
    sum(game_data$recipes$is_alternate),
    nrow(game_data$item_tiers),
    nrow(game_data$generators)
  ))
  invisible(game_data)
}

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

if (sys.nframe() == 0) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  here   <- if (length(script) == 1) dirname(normalizePath(script)) else "data"  # by hand: from api/
  build_game_data(file.path(here, "en-US.json"), file.path(here, "game_data.rds"),
                  file.path(here, "..", "..", "docs", "game_data.json"))
}