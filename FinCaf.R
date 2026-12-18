# ============================================================================
# FinCaf.R | Financing Coffee in Agroforestry
# Main model for FinCaf_Parameters.xlsx and FinCaf_Parameters_Mexico.xlsx.
# Configure scenarios in FinCaf_master.R; see the model documentation.
# Annual activity accounts distinguish cash and economic values, farm states,
# independent parcels, per-coffee-hectare views and whole-farm totals.
# Physical scaling and shared organic allocation occur once at farm scale.
# No automatic crop suitability, nutrient balance, labor capacity or carbon model.
# ============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
})

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
fc_key <- function(x) {
  x <- trimws(tolower(as.character(x)))
  x[is.na(x) | x %in% c("na", "n/a", "not_applicable")] <- ""
  gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", x))
}
fc_text <- function(x) { x <- trimws(as.character(x)); x[is.na(x)] <- ""; x }
fc_num <- function(x) suppressWarnings(as.numeric(trimws(as.character(x))))
fc_first <- function(x, default = NA) if (length(x) && !is.na(x[[1]]) && nzchar(as.character(x[[1]]))) x[[1]] else default
fc_nonneg <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0) stop(name, " must be a finite nonnegative number.", call. = FALSE)
  x
}
fc_fraction <- function(x, name) { fc_nonneg(x, name); if (x > 1) stop(name, " must be a fraction in [0,1].", call. = FALSE); x }
fc_integer <- function(x, name, lo = 0, hi = Inf) {
  fc_nonneg(x, name); if (x != floor(x) || x < lo || x > hi) stop(name, " must be an integer in [", lo, ",", hi, "].", call. = FALSE); as.integer(x)
}
fc_named <- function(x, name, fraction = FALSE, numeric = TRUE) {
  if (is.null(x) || !length(x)) return(if (numeric) setNames(numeric(0), character(0)) else setNames(character(0), character(0)))
  if (is.null(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x))) stop(name, " must be a uniquely named vector.", call. = FALSE)
  if (numeric && (!is.numeric(x) || any(!is.finite(x) | x < 0) || (fraction && any(x > 1)))) stop("Invalid values in ", name, call. = FALSE)
  x
}
fc_pick <- function(x, keys, default = NA) {
  hit <- keys[keys %in% names(x)]
  if (length(hit)) x[[hit[[1]]]] else default
}
fc_one <- function(df, field, value, sheet, required = TRUE) {
  hit <- df[fc_key(df[[field]]) == fc_key(value), , drop = FALSE]
  if (nrow(hit) > 1L || (required && nrow(hit) != 1L)) stop("Expected one row for ", field, " = ", value, " in ", sheet, call. = FALSE)
  hit
}
fc_get <- function(row, field, default = NA) fc_first(row[[field]], default)
fc_amount <- function(row, field, default = NA_real_) fc_num(fc_get(row, field, default))
fc_warn <- function(...) warning(..., call. = FALSE)

# 1. Scenario interface -------------------------------------------------------
# No foreign prices or wages are assumed. illustrative_demo is for tests only.
# Rates are decimal fractions. Monetary fields use one local currency (LCU).

fincaf_scenario <- function(
    profile_id = "TRAD_POLY", farm_state = NULL,
    currency = "MXN", country = NULL, region = NULL,
    area_ha = 1, horizon_years = 20, discount_rate = 0.10,
    interest_rate_finance = 0.03, include_technical_assistance = FALSE,
    coffee_land_mode = "none", coffee_land_price_lcu_ha = 0,
    crop_parcel_profile = "none", crop_parcel_area_ha = 1,
    crop_parcel_land_mode = "none", crop_parcel_land_price_lcu_ha = 0,
    land_purchase_terminal_value_fraction = 1,
    include_milpa = FALSE, include_apiculture = FALSE, apiculture_hives = 10,
    include_perennials = character(0), include_cover_crops = character(0),
    include_soil_conservation = character(0), include_own_ebas = character(0),
    eba_module_scales = NULL, enforce_organic_compatibility = FALSE,
    existing_tree_density_override = NULL, retain_existing_woody_on_new = FALSE,
    retain_existing_components_on_new = FALSE,
    baseline_component_overrides = NULL, component_reference_modules = NULL,
    shade_tree_management_target = NULL, perennial_replacement_share = NULL,
    tree_felling_handling_days_per_tree = NULL,
    removed_tree_salvage_value_lcu_per_tree = 0,
    coffee_removal_days_per_plant = NULL,
    harvest_firewood = FALSE, firewood_harvest_year = NULL,
    firewood_harvest_share = NULL, firewood_kg_per_tree = NULL,
    coffee_density_target = NULL, enable_density_yield_response = FALSE,
    coffee_density_yield_max_change = 0.10, coffee_density_response_min = NULL,
    coffee_density_response_max = NULL, enable_n_yield_response = FALSE,
    n_response_class_override = NULL, n_yield_mult_min = 0.5, n_yield_mult_max = 3,
    enable_fertilizer_module = FALSE, fert_strategy = "baseline",
    fert_program_start_year = 4, fert_target_N_kg_ha = NULL,
    fert_target_P2O5_kg_ha = 0, fert_target_K2O_kg_ha = 0,
    organic_total_kg_ha = NULL, organic_recipe = NULL,
    organic_on_farm_available_kg_farm = NULL, organic_source_by_product = NULL,
    fertilizer_price_source = "local_context", fertilizer_quantity_multipliers = NULL,
    n_fixation_overrides = NULL, mineral_application_days_per_kg = NULL,
    labor_intensity = "baseline", labor_intensity_step = 0.20,
    use_labor_context_wage = TRUE, labor_context_id = NULL, price_context_id = NULL,
    crop_parcel_labor_context_id = NULL, crop_parcel_price_context_id = NULL,
    marketed_share_overrides = NULL, crop_parcel_marketed_share_overrides = NULL,
    price_override_named = NULL, input_price_override_named = NULL,
    coffee_price_premium_pct = 0,
    financing_mode = "none", loan_horizon_years = 15, loan_start_year = 3,
    loan_basis_years = 0:2, illustrative_demo = FALSE) {
  sc <- as.list(environment())
  # as.list(environment()) contains arguments only here, before local work.
  fc_validate_scenario(sc)
}

fc_validate_scenario <- function(sc) {
  for (v in c("include_technical_assistance","include_milpa","include_apiculture","enforce_organic_compatibility","retain_existing_woody_on_new","retain_existing_components_on_new","harvest_firewood","enable_density_yield_response","enable_n_yield_response","enable_fertilizer_module","use_labor_context_wage","illustrative_demo")) {
    if (!is.logical(sc[[v]]) || length(sc[[v]])!=1L || is.na(sc[[v]])) stop(v," must be TRUE or FALSE.")
  }
  sc$profile_id <- toupper(fc_text(sc$profile_id))
  sc$currency <- toupper(fc_text(sc$currency))
  if (length(sc$currency) != 1L || !grepl("^[A-Z]{3}$", sc$currency) || (sc$currency == "XXX" && !isTRUE(sc$illustrative_demo))) stop("Specify one three-letter local currency code (XXX is reserved for illustrative tests).")
  fc_nonneg(sc$area_ha, "area_ha"); if (sc$area_ha <= 0) stop("area_ha must be positive.")
  sc$horizon_years <- fc_integer(sc$horizon_years, "horizon_years", 1, 20)
  for (v in c("discount_rate", "interest_rate_finance", "land_purchase_terminal_value_fraction", "labor_intensity_step", "coffee_price_premium_pct", "coffee_density_yield_max_change")) fc_nonneg(sc[[v]], v)
  for (v in c("coffee_land_mode", "crop_parcel_land_mode")) sc[[v]] <- match.arg(sc[[v]], c("none", "rent", "purchase", "opportunity"))
  for (v in c("coffee_land_price_lcu_ha", "crop_parcel_land_price_lcu_ha")) fc_nonneg(sc[[v]], v)
  sc$crop_parcel_profile <- fc_key(sc$crop_parcel_profile)
  fc_nonneg(sc$crop_parcel_area_ha, "crop_parcel_area_ha")
  if (sc$crop_parcel_profile != "none" && sc$crop_parcel_area_ha <= 0) stop("Selected independent parcel must have positive area.")
  if (sc$crop_parcel_profile == "none" && sc$crop_parcel_land_mode != "none") stop("Independent crop parcel land mode requires a selected crop parcel.")
  if (!is.null(sc$farm_state)) sc$farm_state <- match.arg(sc$farm_state, c("existing", "renovation", "new_establishment"))
  sc$apiculture_hives <- fc_integer(sc$apiculture_hives, "apiculture_hives")
  if (isTRUE(sc$include_apiculture) && sc$apiculture_hives < 1L) stop("Select at least one hive when apiculture is enabled.")
  for (v in c("include_perennials", "include_cover_crops", "include_soil_conservation", "include_own_ebas")) sc[[v]] <- unique(fc_key(sc[[v]])[nzchar(fc_key(sc[[v]]))])
  for (v in c("eba_module_scales", "baseline_component_overrides", "fertilizer_quantity_multipliers", "n_fixation_overrides", "price_override_named", "input_price_override_named")) sc[[v]] <- fc_named(sc[[v]], v)
  for (v in c("perennial_replacement_share", "marketed_share_overrides", "crop_parcel_marketed_share_overrides")) sc[[v]] <- fc_named(sc[[v]], v, fraction = TRUE)
  sc$organic_source_by_product <- fc_named(sc$organic_source_by_product, "organic_source_by_product", numeric = FALSE)
  if (any(!sc$organic_source_by_product %in% c("on_farm", "purchase"))) stop("Organic sourcing overrides must be 'on_farm' or 'purchase'.")
  sc$component_reference_modules <- fc_named(sc$component_reference_modules, "component_reference_modules", numeric = FALSE)
  for (v in c("existing_tree_density_override", "shade_tree_management_target", "tree_felling_handling_days_per_tree", "removed_tree_salvage_value_lcu_per_tree", "coffee_removal_days_per_plant", "firewood_kg_per_tree", "coffee_density_target", "coffee_density_response_min", "coffee_density_response_max", "organic_total_kg_ha", "mineral_application_days_per_kg")) if (!is.null(sc[[v]])) fc_nonneg(sc[[v]], v)
  if (!is.null(sc$firewood_harvest_share)) fc_fraction(sc$firewood_harvest_share, "firewood_harvest_share")
  if (!is.null(sc$firewood_harvest_year)) fc_integer(sc$firewood_harvest_year, "firewood_harvest_year", 1, 20)
  fc_nonneg(sc$n_yield_mult_min, "n_yield_mult_min"); fc_nonneg(sc$n_yield_mult_max, "n_yield_mult_max")
  if (sc$n_yield_mult_min > 1 || sc$n_yield_mult_max < 1) stop("N multiplier bounds must contain 1.")
  sc$fert_strategy <- match.arg(sc$fert_strategy, c("baseline", "organic_only", "mineral_blended", "mineral_dap_only", "mixed_topup"))
  sc$fertilizer_price_source <- match.arg(sc$fertilizer_price_source, c("local_context", "parameters", "catalogue"))
  sc$fert_program_start_year <- fc_integer(sc$fert_program_start_year, "fert_program_start_year", 0, 20)
  if (isTRUE(sc$enable_fertilizer_module) && sc$fert_strategy != "baseline" && sc$fert_program_start_year > sc$horizon_years) stop("Fertilizer program starts after analysis horizon.")
  if (isTRUE(sc$enable_fertilizer_module) && sc$fert_strategy != "baseline" && length(sc$fertilizer_quantity_multipliers)) stop("Use baseline fertilizer multipliers OR a replacement program, not both.")
  sc$labor_intensity <- match.arg(sc$labor_intensity, c("baseline", "low", "mid", "high"))
  sc$financing_mode <- match.arg(sc$financing_mode, c("none", "implicit_balance", "transition_loan"))
  sc$loan_start_year <- fc_integer(sc$loan_start_year, "loan_start_year", 1, 20)
  sc$loan_horizon_years <- fc_integer(sc$loan_horizon_years, "loan_horizon_years", 1, 20)
  if (!length(sc$loan_basis_years) || any(!is.finite(sc$loan_basis_years) | sc$loan_basis_years < 0 | sc$loan_basis_years != floor(sc$loan_basis_years))) stop("loan_basis_years must contain nonnegative whole years.")
  sc$loan_basis_years <- sort(unique(as.integer(sc$loan_basis_years)))
  if (max(sc$loan_basis_years) > sc$horizon_years) stop("loan_basis_years outside model horizon.")
  if (sc$financing_mode == "transition_loan" && sc$loan_start_year + sc$loan_horizon_years - 1 > sc$horizon_years) stop("Loan repayment must finish within horizon; change start, duration or horizon.")
  if (!is.null(sc$organic_on_farm_available_kg_farm)) {
    a <- sc$organic_on_farm_available_kg_farm
    if (!is.numeric(a) || any(!is.finite(a) | a < 0) || (length(a) > 1L && (is.null(names(a)) || !all(as.character(0:sc$horizon_years) %in% names(a)) || anyDuplicated(names(a))))) stop("Organic farm capacity must be a scalar or a named vector covering all years 0:T.")
  }
  sc
}

# 2. Workbook readers --------------------------------------------------------
# Read text to keep explicit blanks distinct from numeric zero. A workbook
# override is intended for regression fixtures, never silently applied.
fc_workbook <- function(path, sheet_overrides = list()) {
  if (!file.exists(path)) stop("Parameter workbook not found: ", path)
  sheet_names <- readxl::excel_sheets(path)
  required <- c("Profile_metadata", "Baseline_components", "Farm_parameter", "EBA_module_metadata",
                "Crop_parcel_metadata", "Labor_context", "Fertilizer_price_context", "Fertilizer_catalogue",
                "Organic_fertilizer_rules", "Farm_organic_supply", "Tree_management_reference", "Marketed_share", "Yield_response_reference")
  if (!all(required %in% sheet_names)) stop("FinCaf parameter workbook is missing required worksheets: ", paste(setdiff(required, sheet_names), collapse = ", "))
  cache <- new.env(parent = emptyenv())
  function(sheet) {
    if (exists(sheet, envir = cache, inherits = FALSE)) return(get(sheet, envir = cache))
    if (!sheet %in% sheet_names) stop("Missing sheet: ", sheet)
    x <- if (sheet %in% names(sheet_overrides)) as.data.frame(sheet_overrides[[sheet]], stringsAsFactors = FALSE) else
      as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text", trim_ws = TRUE), stringsAsFactors = FALSE)
    names(x) <- fc_key(names(x))
    if (anyDuplicated(names(x))) stop("Duplicate normalized column names in ", sheet)
    assign(sheet, x, envir = cache)
    x
  }
}
fc_cols <- function(x, cols, sheet) {
  if (!all(cols %in% names(x))) stop("Missing column(s) in ", sheet, ": ", paste(setdiff(cols, names(x)), collapse = ", "))
  invisible(TRUE)
}

read_parameter_sheet_long <- function(book, sheet, module_id, account_id, select_modules = NULL) {
  x <- book(sheet)
  qcols <- paste0("quantity_y", 0:20)
  needed <- c("econ_type", "production_cycle", "input", "description", "product", "unit", "unit_value", "unit_quantity", "resource_use", "cash_cost_share", "labor_group", "scaling_driver", "scaling_elasticity", "source_id", "enterprise_id", "parcel_id", "market_form", "quantity_basis", "activation_rule", "fertilizer_labor_role", "fertilizer_id", qcols)
  fc_cols(x, needed, sheet)
  x$source_row <- seq_len(nrow(x)) + 1L
  if (!is.null(select_modules)) {
    fc_cols(x, "module_id", sheet)
    x <- x[fc_key(x$module_id) %in% select_modules, , drop = FALSE]
    if (!nrow(x)) stop("Selected module not found: ", paste(select_modules, collapse = ", "), " in ", sheet)
    x$module_id <- fc_key(x$module_id)
  } else x$module_id <- module_id
  x$source_sheet <- sheet
  x$row_uid <- paste0(sheet, "::", x$source_row)
  x$account_id <- account_id
  for (v in c("econ_type", "input", "product", "resource_use", "production_cycle", "labor_group", "scaling_driver", "enterprise_id", "parcel_id", "market_form", "quantity_basis", "activation_rule", "fertilizer_labor_role", "fertilizer_id")) x[[v]] <- fc_key(x[[v]])
  for (v in c("description", "unit", "unit_quantity", "source_id")) x[[v]] <- fc_text(x[[v]])
  for (v in c("unit_value", "cash_cost_share", "scaling_elasticity", qcols)) {
    z <- fc_text(x[[v]]); n <- fc_num(z)
    if (any(nzchar(z) & !is.finite(n))) stop("Non-numeric input in ", sheet, " column ", v, "; use numeric values, not dashes or percentages as text.")
    x[[v]] <- n
  }
  x$scaling_elasticity[is.na(x$scaling_elasticity)] <- 1
  x$type <- x$econ_type
  x$system <- ifelse(x$parcel_id == "crop_parcel", "CROP_PARCEL", ifelse(x$enterprise_id == "apiculture", "APICULTURE", ifelse(x$enterprise_id == "milpa", "MILPA", "CAFE")))
  x <- tidyr::pivot_longer(x, cols = all_of(qcols), names_to = "year", values_to = "quantity")
  x$year <- as.integer(sub("quantity_y", "", x$year))
  x$baseline_quantity <- x$quantity
  x$unit_value_parameter <- x$unit_value
  as.data.frame(x)
}
fc_generated <- function(module_id, account_id, enterprise_id, parcel_id, type, cycle, input, desc, product,
                         unit, unit_quantity, year, quantity, unit_value = NA_real_, resource_use = "purchase",
                         labor_group = "", fertilizer_id = "", role = "", market_form = "", basis = "farm_absolute", source_id = "USER_SCENARIO") {
  n <- max(length(year), length(quantity))
  data.frame(source_sheet = "Scenario", source_row = NA_integer_, row_uid = paste0("Scenario::", module_id, "::", desc, "::", product),
    module_id = module_id, account_id = account_id, enterprise_id = enterprise_id, parcel_id = parcel_id,
    type = type, econ_type = type, system = ifelse(parcel_id == "crop_parcel", "CROP_PARCEL", ifelse(enterprise_id == "apiculture", "APICULTURE", ifelse(enterprise_id == "milpa", "MILPA", "CAFE"))),
    production_cycle = cycle, input = input, description = desc, product = product, activity = desc,
    unit = unit, unit_quantity = unit_quantity, unit_value = unit_value, unit_value_parameter = unit_value,
    resource_use = resource_use, cash_cost_share = NA_real_, labor_group = labor_group,
    scaling_driver = "", scaling_elasticity = 1, source_id = source_id,
    year = rep(year, length.out = n), quantity = rep(quantity, length.out = n), baseline_quantity = 0,
    fertilizer_id = fertilizer_id, fertilizer_labor_role = role, market_form = market_form,
    quantity_basis = basis, activation_rule = "scenario", stringsAsFactors = FALSE)
}
fc_validate_quantities <- function(e) {
  bad <- which(!is.finite(e$quantity) | e$quantity < 0)
  if (length(bad)) stop("Missing/invalid annual quantity (0 is deliberate zero): ", paste(head(paste0(e$row_uid[bad], " year ", e$year[bad]), 25), collapse = "; "), if (length(bad) > 25) " ..." else "", call. = FALSE)
  active <- e$quantity > 0
  if (any(active & !e$type %in% c("investment_cost", "variable_cost", "fixed_cost", "income"))) stop("Unknown econ_type in active row.")
  if (any(active & (!nzchar(e$enterprise_id) | !e$parcel_id %in% c("coffee_parcel", "crop_parcel", "farm")))) stop("Active rows require enterprise_id and valid parcel_id: ", paste(unique(e$row_uid[active & (!nzchar(e$enterprise_id) | !e$parcel_id %in% c("coffee_parcel", "crop_parcel", "farm"))]), collapse = ", "))
  if (any(active & (!is.finite(e$scaling_elasticity) | e$scaling_elasticity < 0))) stop("Invalid scaling elasticity in active rows.")
  invisible(TRUE)
}

# 3. Profiles, farm states and existing companion crops -----------------------
apply_profile_farm_state <- function(e, meta, farm_state) {
  # Existing farm convention: year 0 = no establishment; years 1:T use
  # mature-year variable/fixed costs and output. Renovation/new use schedules.
  if (farm_state != "existing") return(e)
  mature <- fc_integer(fc_amount(meta, "mature_reference_year"), "mature_reference_year", 1, 20)
  base <- e[e$year == mature, c("row_uid", "quantity")]
  ix <- e$enterprise_id == "coffee" & e$year >= 1 & e$type %in% c("variable_cost", "fixed_cost", "income")
  e$quantity[ix] <- base$quantity[match(e$row_uid[ix], base$row_uid)]
  e$quantity[e$enterprise_id == "coffee" & (e$type == "investment_cost" | e$year == 0)] <- 0
  e$baseline_quantity <- e$quantity
  e
}
fc_meta_module <- function(meta, id) fc_one(meta, "module_id", id, "EBA_module_metadata")
fc_module <- function(book, meta, id, account = "additional_eba", scale = 1, module_label = id) {
  m <- fc_meta_module(meta, id)
  sheet <- fc_get(m, "bundle_sheet")
  x <- read_parameter_sheet_long(book, sheet, id, account, select_modules = id)
  x$module_id <- module_label
  x$reference_module_id <- id
  x$row_uid <- paste0(x$row_uid, "::", module_label)
  x$quantity <- x$quantity * scale
  x$baseline_quantity <- x$quantity
  x
}
fc_initial_plant_count <- function(x) {
  z <- x[x$input == "plant" & is.finite(x$quantity) & x$quantity > 0, , drop = FALSE]
  if (!nrow(z)) return(0)
  sum(z$quantity[z$year == min(z$year)])
}
fc_existing_components <- function(profile, book, meta, eba_meta, sc) {
  inv <- book("Baseline_components")
  inv <- inv[fc_key(inv$profile_id) == fc_key(sc$profile_id), , drop = FALSE]
  if (anyDuplicated(fc_key(inv$component_id))) stop("Duplicate component IDs in Baseline_components for profile.")
  isprod <- fc_num(inv$productive_component) == 1
  isprod[is.na(isprod)] <- FALSE
  p <- inv[isprod, , drop = FALSE]
  counts <- setNames(fc_num(p$existing_stems_ha), fc_key(p$component_id))
  if (any(!is.finite(counts) | counts < 0)) stop("Existing productive component counts must be nonnegative.")
  # Metadata columns anchor the calibrated reference schedules.
  # Baseline_components is the stock authority. Overrides are starting-state
  # sensitivities, not investments/removal operations.
  target <- counts
  if (sc$farm_state == "new_establishment" && !isTRUE(sc$retain_existing_components_on_new)) target[] <- 0
  if (length(sc$baseline_component_overrides)) target[names(sc$baseline_component_overrides)] <- sc$baseline_component_overrides
  existing <- profile$activation_rule == "existing_component"
  base_rows <- profile[existing, , drop = FALSE]
  missing_stock <- setdiff(unique(base_rows$enterprise_id[is.finite(base_rows$quantity) & base_rows$quantity > 0]), names(target))
  if (length(missing_stock)) stop("Positive existing-component schedule without a corresponding starting stock: ", paste(missing_stock, collapse=", "), ". Complete Baseline_components or supply an explicit override.")
  out <- profile[!existing, , drop = FALSE]
  # New establishment may contain user-defined non-coffee rows in Cafe_own;
  # users must explicitly label existing stock rows as existing_component.
  for (id in unique(c(names(target), unique(base_rows$enterprise_id)))) {
    old <- fc_pick(counts, id, 0)
    tgt <- fc_pick(target, id, 0)
    if (tgt <= 0) next
    z <- base_rows[base_rows$enterprise_id == id, , drop = FALSE]
    anchor <- if (id %in% c("cacao", "banana")) fc_amount(meta, paste0("existing_", id, "_stems_ha"), old) else old
    if (nrow(z) && is.finite(anchor) && anchor > 0) {
      z$quantity <- z$quantity * tgt / anchor
      z$baseline_quantity <- z$quantity
    } else {
      ref <- fc_pick(sc$component_reference_modules, id, NA_character_)
      if (is.na(ref)) ref <- fc_first(p$reference_module_id[fc_key(p$component_id) == id], id)
      m <- fc_meta_module(eba_meta, ref)
      extent <- fc_amount(m, "reference_extent")
      mature <- fc_integer(fc_amount(m, "reference_mature_year"), paste(ref, "mature reference year"), 1, 20)
      if (!is.finite(extent) || extent <= 0) stop("Existing custom component needs positive reference_extent and a mature-year module: ", id)
      z <- fc_module(book, eba_meta, ref, account = sc$profile_id, scale = tgt/extent, module_label = "profile")
      z <- z[z$type != "investment_cost" & z$activation_rule != "firewood_harvest", , drop = FALSE]
      v <- z[z$year == mature, c("row_uid", "quantity")]
      z$quantity <- ifelse(z$year == 0, 0, v$quantity[match(z$row_uid, v$row_uid)])
      z$baseline_quantity <- z$quantity
      z$enterprise_id <- id; z$activation_rule <- "existing_component"; z$parcel_id <- "coffee_parcel"
      z$row_uid <- paste0(z$row_uid, "::existing::", id)
    }
    out <- bind_rows(out, z)
  }
  # No automatic shade effect from productive stems.
  woody <- inv[fc_key(inv$woody_stock_accounting) == "included_in_woody_stock", , drop = FALSE]
  woody_count <- sum(fc_num(woody$existing_stems_ha))
  ref_woody <- fc_amount(meta, "shade_tree_density_base_trees_ha")
  if (!is.finite(ref_woody) || ref_woody < 0) stop("Profile_metadata must specify initial reference woody shade density (0 for full sun).")
  if (nrow(woody) && (!is.finite(woody_count) || abs(woody_count - ref_woody) > 1e-8)) stop("Baseline_components woody stock does not reconcile with Profile_metadata. Update both or use starting-density scenario override.")
  stock <- data.frame(component_id = as.character(names(target)), reference_count_ha = as.numeric(counts[names(target)]), starting_count_ha = as.numeric(target), stringsAsFactors = FALSE)
  stock$reference_count_ha[is.na(stock$reference_count_ha)] <- 0
  list(rows = out, stock = stock, ref_woody = ref_woody)
}

# 4. Selected modules and tree accounting ------------------------------------
fc_tree_management <- function(e, book, meta, eba_meta, tree_ref, ref_woody, sc) {
  start <- if (sc$farm_state == "new_establishment" && !isTRUE(sc$retain_existing_woody_on_new)) 0 else ref_woody
  start <- sc$existing_tree_density_override %||% start
  target <- sc$shade_tree_management_target %||% start
  added <- max(0, target - start); direct_removed <- max(0, start - target)
  if (added > 0) {
    id <- fc_key(fc_get(tree_ref, "young_shade_tree_reference_module", "woody_shade_trees"))
    ref <- fc_module(book, eba_meta, id)
    k <- fc_initial_plant_count(ref)
    if (k <= 0) stop("No positive initial planting in shade-tree module.")
    e <- bind_rows(e, fc_module(book, eba_meta, id, scale = added/k, module_label = "shade_tree_management_addition"))
  }
  selected <- unique(sc$include_perennials)
  stems <- lapply(selected, function(id) {
    m <- fc_meta_module(eba_meta, id)
    n <- if (fc_amount(m, "counts_as_perennial_stem", 0) == 1) fc_initial_plant_count(e[e$module_id == id, ]) else 0
    can <- fc_amount(m, "can_replace_existing_shade", 0) == 1
    sh <- fc_pick(sc$perennial_replacement_share, id, fc_amount(m, "default_replacement_share", 0))
    fc_fraction(sh, paste(id, "replacement share"))
    if (!can && sh > 0) stop(id, " is not marked as able to replace existing woody shade.")
    data.frame(module_id = id, perennial_role = fc_get(m, "perennial_role", ""), new_stems_ha = n,
      counts_as_shade_tree = fc_amount(m, "counts_as_shade_tree", 0), can_replace_existing_shade = as.numeric(can),
      requested_replacement_share = sh, requested_mature_replacement_ha = n * sh)
  })
  repl <- if (length(stems)) bind_rows(stems) else data.frame(module_id = character(), perennial_role = character(), new_stems_ha = numeric(), counts_as_shade_tree = numeric(), can_replace_existing_shade = numeric(), requested_replacement_share = numeric(), requested_mature_replacement_ha = numeric())
  if (length(setdiff(names(sc$perennial_replacement_share), selected))) stop("Replacement shares must refer to selected perennial modules.")
  req <- sum(repl$requested_mature_replacement_ha)
  avail <- start - direct_removed
  repl$realized_mature_replacement_ha <- repl$requested_mature_replacement_ha * (if (req > 0) min(1, avail/req) else 1)
  replaced <- sum(repl$realized_mature_replacement_ha); removed <- direct_removed + replaced
  mature_final <- start - removed
  new_shade_mod <- sum(repl$new_stems_ha[repl$counts_as_shade_tree == 1])
  productive <- sum(repl$new_stems_ha[grepl("^productive", repl$perennial_role)])
  tree_scale <- if (ref_woody > 0) mature_final/ref_woody else 1
  if (removed > 0) {
    days <- sc$tree_felling_handling_days_per_tree %||% fc_amount(tree_ref, "felling_handling_days_per_mature_tree")
    salvage <- sc$removed_tree_salvage_value_lcu_per_tree %||% fc_amount(tree_ref, "default_salvage_value_lcu_per_tree")
    fc_nonneg(days, "tree_felling_handling_days_per_tree"); fc_nonneg(salvage, "removed_tree_salvage_value_lcu_per_tree (explicit zero means no sale)")
    e <- bind_rows(e, fc_generated("tree_management_removal", "additional_eba", "woody_shade_trees", "coffee_parcel", "investment_cost", "crop_establishment", "labor", "mature_tree_felling_handling", "mature_shade_trees", "LCU/day", "day/ha", 1, removed*days, resource_use = "fam_hire", labor_group = "establishment", basis = "coffee_hectare"))
    if (salvage > 0) e <- bind_rows(e, fc_generated("tree_management_removal", "tree_salvage", "woody_shade_trees", "coffee_parcel", "income", "crop_establishment", "", "mature_tree_salvage", "removed_wood", "LCU/tree", "tree/ha", 1, removed, unit_value = salvage, market_form = "standing_wood", basis = "coffee_hectare"))
  }
  # Firewood only from new woody cohort(s), not the retained mature canopy.
  fire_rows <- e$activation_rule == "firewood_harvest"
  e$quantity[fire_rows] <- 0
  fyear <- sc$firewood_harvest_year %||% fc_amount(tree_ref, "firewood_harvest_year", 20)
  fshare <- sc$firewood_harvest_share %||% fc_amount(tree_ref, "firewood_harvest_share", 1)
  kg <- sc$firewood_kg_per_tree %||% fc_amount(tree_ref, "firewood_kg_per_harvested_tree", 144)
  woody_modules <- unique(e$module_id[e$enterprise_id == "woody_shade_trees" & fire_rows])
  harvested <- 0
  if (isTRUE(sc$harvest_firewood)) {
    fc_integer(fyear, "firewood_harvest_year", 1, sc$horizon_years); fc_fraction(fshare, "firewood_harvest_share"); fc_nonneg(kg, "firewood_kg_per_tree")
    if (!length(woody_modules)) stop("Firewood harvest requires selected or management-added woody shade trees.")
    for (mid in woody_modules) {
      z <- e[e$module_id == mid, , drop = FALSE]; n <- fc_initial_plant_count(z)
      if (n > 0 && fyear < min(z$year[z$input == "plant" & z$quantity > 0])) stop("Cannot harvest woody cohort before it is planted.")
      i <- e$module_id == mid & fire_rows & e$year == fyear
      if (!any(i & e$type == "income") || !any(i & e$input == "labor")) stop("Missing conditional firewood income/felling schedule.")
      e$quantity[i & e$type == "income"] <- n * fshare * kg
      # Scale original reference felling days (3 days / 30 trees) from the
      # full conditional row series, not the previously zeroed quantity.
      e$quantity[i & e$input == "labor"] <- max(z$baseline_quantity[z$activation_rule == "firewood_harvest" & z$input == "labor"]) * fshare
      j <- e$module_id == mid & e$year > fyear & e$production_cycle == "growth_maintenance"
      e$quantity[j] <- e$quantity[j] * (1-fshare)
      harvested <- harvested + n*fshare
    }
    if (fyear != 20) fc_warn("Firewood age-specific biomass is not modeled: confirm kg/tree and felling labor for the chosen harvest year.")
  }
  yr <- 0:sc$horizon_years
  woody_selected<-repl$module_id[repl$counts_as_shade_tree==1]
  if (added>0) woody_selected<-c(woody_selected,"shade_tree_management_addition")
  young_by_year<-numeric(length(yr))
  for(mid in woody_selected) {
    z<-e[e$module_id==mid & e$input=="plant" & e$quantity>0,,drop=FALSE]
    if(nrow(z)) young_by_year[yr>=min(z$year)]<-young_by_year[yr>=min(z$year)]+sum(z$quantity[z$year==min(z$year)])
  }
  tree_annual <- data.frame(year = yr,
    mature_woody_trees_ha = ifelse(yr == 0, start, mature_final),
    new_woody_trees_ha = young_by_year - ifelse(isTRUE(sc$harvest_firewood) & yr >= fyear, harvested, 0),
    harvested_firewood_trees_ha = ifelse(isTRUE(sc$harvest_firewood) & yr == fyear, harvested, 0))
  tree_annual$total_woody_shade_trees_ha <- tree_annual$mature_woody_trees_ha + tree_annual$new_woody_trees_ha
  tree_accounting <- data.frame(profile_reference_mature_shade_trees_ha = ref_woody, starting_mature_shade_trees_ha = start,
    direct_management_target_shade_trees_ha = target, mature_shade_trees_removed_by_management_ha = direct_removed,
    new_shade_trees_from_management_ha = added, mature_shade_trees_replaced_by_perennials_ha = replaced,
    mature_shade_trees_final_ha = mature_final, new_shade_trees_from_selected_modules_ha = new_shade_mod,
    new_shade_trees_total_ha = added + new_shade_mod, productive_perennial_stems_ha = productive,
    total_selected_perennial_stems_ha = sum(repl$new_stems_ha), total_shade_tree_stems_ha = tail(tree_annual$total_woody_shade_trees_ha,1),
    mature_tree_removals_total_ha = removed, shade_management_scale = tree_scale, firewood_harvested_trees_ha = harvested)
  list(rows = e, accounting = tree_accounting, annual = tree_annual, replacement_table = repl)
}

fc_area_scale <- function(e, sc) {
  fac <- rep(NA_real_, nrow(e))
  fac[e$quantity_basis == "coffee_hectare"] <- sc$area_ha
  fac[e$quantity_basis == "crop_parcel_hectare"] <- sc$crop_parcel_area_ha
  fac[e$quantity_basis == "apiary_10_hives"] <- sc$apiculture_hives/10
  fac[e$quantity_basis %in% c("apiary_fixed", "farm_absolute")] <- 1
  # Explicit user_defined basis must be resolved to a real basis in activity rows.
  if (any(!is.finite(fac) & (is.na(e$quantity) | e$quantity != 0))) stop("Unrecognized quantity_basis in active rows: ", paste(unique(e$quantity_basis[!is.finite(fac)]), collapse = ", "))
  fac[!is.finite(fac)] <- 1
  e$quantity_reference_basis <- e$quantity
  e$area_or_hive_scale <- fac
  e$quantity <- e$quantity * fac
  e$baseline_quantity <- e$baseline_quantity * fac
  e
}

# 5. Fertilizer programs, whole-farm sourcing and labor ------------------------
fc_catalogue <- function(book) {
  cat <- book("Fertilizer_catalogue")
  fc_cols(cat, c("fertilizer_id", "category", "n_fraction", "p2o5_fraction", "k2o_fraction", "n_availability_fraction", "reference_price_lcu_kg", "organic_compatible"), "Fertilizer_catalogue")
  cat$fertilizer_id <- fc_key(cat$fertilizer_id); cat$category <- fc_key(cat$category)
  if (anyDuplicated(cat$fertilizer_id) || any(!nzchar(cat$fertilizer_id))) stop("Fertilizer catalogue IDs must be unique and nonblank.")
  for (v in c("n_fraction", "p2o5_fraction", "k2o_fraction", "n_availability_fraction", "organic_compatible", "reference_price_lcu_kg")) {
    z <- fc_text(cat[[v]]); cat[[v]] <- fc_num(z)
    if (any(nzchar(z) & !is.finite(cat[[v]]))) stop("Invalid numeric value in Fertilizer_catalogue: ", v)
    if (v != "reference_price_lcu_kg" && any(cat[[v]] < 0 | cat[[v]] > 1, na.rm = TRUE)) stop("Catalogue fractions must be 0-1: ", v)
  }
  cat
}
fc_fert_rows <- function(e, cat) {
  z <- e[e$input == "fertilizer" & e$quantity > 0 & e$type != "income", , drop = FALSE]
  idx <- match(z$fertilizer_id, cat$fertilizer_id)
  if (anyNA(idx)) stop("Active fertilizer requires catalogue fertilizer_id: ", paste(unique(z$row_uid[is.na(idx)]), collapse = ", "))
  z$fert_category <- cat$category[idx]; z$is_organic <- grepl("^organic", z$fert_category)
  z
}
fc_coffee_program_row <- function(e) e$enterprise_id == "coffee" & e$parcel_id == "coffee_parcel" & e$module_id %in% c("profile", "fertilizer_scenario") & e$production_cycle == "growth_maintenance"

fert_solve_mineral_blended <- function(N, P, K, catalogue) {
  # Sequential P -> remaining N -> remaining K, using catalogue grades.
  grade <- fc_one(catalogue, "fertilizer_id", "npk_18_12_06", "Fertilizer_catalogue")
  u <- fc_one(catalogue, "fertilizer_id", "urea_46_0_0", "Fertilizer_catalogue")
  k <- fc_one(catalogue, "fertilizer_id", "kcl_0_0_60", "Fertilizer_catalogue")
  stopifnot(is.finite(grade$p2o5_fraction), grade$p2o5_fraction > 0, is.finite(grade$n_fraction), is.finite(grade$k2o_fraction), u$n_fraction > 0, k$k2o_fraction > 0)
  npk <- P/grade$p2o5_fraction
  c(npk_18_12_06 = npk, urea_46_0_0 = max(0, (N-grade$n_fraction*npk)/u$n_fraction), kcl_0_0_60 = max(0, (K-grade$k2o_fraction*npk)/k$k2o_fraction))
}
fert_solve_mineral_dap <- function(N, P, K, catalogue) {
  grade <- fc_one(catalogue, "fertilizer_id", "dap", "Fertilizer_catalogue")
  u <- fc_one(catalogue, "fertilizer_id", "urea_46_0_0", "Fertilizer_catalogue")
  k <- fc_one(catalogue, "fertilizer_id", "kcl_0_0_60", "Fertilizer_catalogue")
  stopifnot(grade$p2o5_fraction > 0, is.finite(grade$n_fraction), is.finite(grade$k2o_fraction), u$n_fraction > 0, k$k2o_fraction > 0)
  dap <- P/grade$p2o5_fraction
  c(dap = dap, urea_46_0_0 = max(0, (N-grade$n_fraction*dap)/u$n_fraction), kcl_0_0_60 = max(0, (K-grade$k2o_fraction*dap)/k$k2o_fraction))
}
fc_fertilizer_program <- function(e, sc, cat) {
  ix <- fc_coffee_program_row(e) & e$input == "fertilizer"
  if (length(sc$fertilizer_quantity_multipliers)) {
    unknown <- setdiff(names(sc$fertilizer_quantity_multipliers), unique(e$fertilizer_id[ix]))
    if (length(unknown)) stop("Fertilizer multiplier not found in baseline coffee program: ", paste(unknown, collapse = ", "))
    for (id in names(sc$fertilizer_quantity_multipliers)) e$quantity[ix & e$fertilizer_id == id] <- e$quantity[ix & e$fertilizer_id == id] * sc$fertilizer_quantity_multipliers[[id]]
  }
  if (!isTRUE(sc$enable_fertilizer_module) || sc$fert_strategy == "baseline") return(e)
  strategy <- sc$fert_strategy
  q <- numeric(0)
  if (strategy %in% c("organic_only", "mixed_topup")) {
    fc_nonneg(sc$organic_total_kg_ha, "organic_total_kg_ha"); if (sc$organic_total_kg_ha <= 0) stop("Organic program must have positive total mass.")
    recipe <- fc_named(sc$organic_recipe, "organic_recipe")
    if (!length(recipe) || sum(recipe) <= 0) stop("Provide a positive named organic recipe.")
    recipe <- recipe[recipe > 0]/sum(recipe[recipe > 0]); ixcat <- match(names(recipe), cat$fertilizer_id)
    if (anyNA(ixcat) || any(is.na(cat$organic_compatible[ixcat]) | cat$organic_compatible[ixcat] != 1)) stop("Organic recipe must use catalogue organic-compatible products.")
    q <- sc$organic_total_kg_ha * recipe
  }
  if (strategy %in% c("mineral_blended", "mineral_dap_only", "mixed_topup")) {
    N <- fc_nonneg(sc$fert_target_N_kg_ha, "fert_target_N_kg_ha")
    P <- fc_nonneg(sc$fert_target_P2O5_kg_ha, "fert_target_P2O5_kg_ha")
    K <- fc_nonneg(sc$fert_target_K2O_kg_ha, "fert_target_K2O_kg_ha")
    if (strategy == "mixed_topup") {
      ixcat <- match(names(q), cat$fertilizer_id)
      ne <- q*cat$n_fraction[ixcat]*cat$n_availability_fraction[ixcat]
      if (any(!is.finite(ne))) stop("Mixed strategy needs organic N content and N availability for every recipe product.")
      N <- max(0, N - sum(ne)) # Organic P/K is not credited in top-up.
    }
    minq <- if (strategy == "mineral_dap_only") fert_solve_mineral_dap(N,P,K,cat) else fert_solve_mineral_blended(N,P,K,cat)
    q <- c(q, minq)
  }
  # Only the coffee maintenance program is replaced, not companion/MILPA
  # fertilizer nor one-time establishment applications.
  kill <- fc_coffee_program_row(e) & e$year >= sc$fert_program_start_year & (e$input == "fertilizer" | (e$input == "labor" & e$fertilizer_labor_role %in% c("preparation", "application")))
  e <- e[!kill, , drop = FALSE]
  years <- seq.int(sc$fert_program_start_year, sc$horizon_years)
  for (id in names(q)[q > 0]) {
    org <- grepl("^organic", cat$category[match(id, cat$fertilizer_id)])
    e <- bind_rows(e, fc_generated("fertilizer_scenario", sc$profile_id, "coffee", "coffee_parcel", "variable_cost", "growth_maintenance", "fertilizer", id, id,
      "LCU/kg", "kg/ha", years, q[[id]], resource_use = if (org) "on_farm" else "purchase", fertilizer_id = id, basis = "coffee_hectare"))
  }
  e
}

fc_supply_cap <- function(sc, rules, year) {
  x <- sc$organic_on_farm_available_kg_farm
  if (is.null(x)) return(fc_amount(rules, "default_on_farm_available_kg_farm"))
  if (length(x) == 1L) as.numeric(x) else as.numeric(x[[as.character(year)]])
}
fc_allocate_organic <- function(e, sc, cat, rules, supply) {
  f <- fc_fert_rows(e, cat)
  # Product-level explicit overrides can be scoped as module::product or
  # enterprise::product. They deliberately change the workbook source choice.
  e$requested_resource_use <- e$resource_use
  idx <- which(e$input == "fertilizer" & e$quantity > 0 & e$type != "income")
  for (i in idx) {
    j <- match(e$fertilizer_id[i], cat$fertilizer_id)
    org <- grepl("^organic", cat$category[j])
    if (org) e$requested_resource_use[i] <- fc_pick(sc$organic_source_by_product,
      c(paste(e$module_id[i],e$fertilizer_id[i],sep="::"),paste(e$enterprise_id[i],e$fertilizer_id[i],sep="::"), e$fertilizer_id[i]), e$resource_use[i])
    if (!e$requested_resource_use[i] %in% c("on_farm", "purchase")) stop("Specify purchase/on_farm for fertilizer: ", e$row_uid[i])
    if (!org && e$requested_resource_use[i] == "on_farm") stop("Non-organic fertilizer cannot draw from the organic resource pool.")
    if (e$requested_resource_use[i] == "on_farm" && fc_key(e$unit[i]) != "lcu_kg") stop("Shared organic supply is a mass (kg) budget. Convert liquid fertilizer explicitly or purchase it separately: ", e$row_uid[i])
  }
  org_ids <- cat$fertilizer_id[grepl("^organic",cat$category)]
  oi <- idx[e$fertilizer_id[idx] %in% org_ids]
  out <- e; out$internal_allocated_kg <- 0; out$external_allocated_kg <- 0
  # Allocation diagnostic is absolute farm kg, not per hectare.
  alloc <- data.frame(row_uid=character(), year=integer(), parcel_id=character(), module_id=character(), enterprise_id=character(), fertilizer_id=character(), requested_source=character(), requested_kg=numeric(), on_farm_kg=numeric(), purchased_kg=numeric(), stringsAsFactors=FALSE)
  supply$fertilizer_id <- fc_key(supply$fertilizer_id)
  if (anyDuplicated(supply$fertilizer_id)) stop("Duplicate fertilizer IDs in Farm_organic_supply.")
  # Liquid purchases are accounted financially but not pooled in kg.
  oi <- oi[fc_key(e$unit[oi]) == "lcu_kg"]
  other <- setdiff(idx, oi)
  changed <- other[out$resource_use[other] != out$requested_resource_use[other]]
  out$resource_use[other] <- out$requested_resource_use[other]
  out$cash_cost_share[changed] <- 1
  if (!length(oi)) return(list(rows=out, allocation=alloc))
  for (y in 0:sc$horizon_years) {
    j <- oi[e$year[oi] == y]; if (!length(j)) next
    cand <- ifelse(e$requested_resource_use[j] == "on_farm",e$quantity[j],0)
    on <- cand
    for (id in unique(e$fertilizer_id[j])) {
      z <- which(e$fertilizer_id[j] == id)
      raw <- supply[supply$fertilizer_id == id,paste0("quantity_y",y),drop=TRUE]
      cap <- fc_num(raw)
      if (length(raw) && nzchar(fc_text(raw)) && (!is.finite(cap) || cap < 0)) stop("Invalid product-specific on-farm capacity: ",id," year ",y)
      if (length(cap) && is.finite(cap) && sum(on[z]) > 0) on[z] <- on[z] * min(1,cap/sum(on[z]))
    }
    if (sum(on) > 0) {
      totalcap <- fc_supply_cap(sc,rules,y); fc_nonneg(totalcap, paste("Whole-farm organic supply cap in year",y))
      on <- on * min(1,totalcap/sum(on))
    }
    bought <- pmax(0,e$quantity[j]-on)
    alloc <- bind_rows(alloc,data.frame(row_uid=e$row_uid[j],year=y,parcel_id=e$parcel_id[j],module_id=e$module_id[j],enterprise_id=e$enterprise_id[j],fertilizer_id=e$fertilizer_id[j],requested_source=e$requested_resource_use[j],requested_kg=e$quantity[j],on_farm_kg=on,purchased_kg=bought))
    out$internal_allocated_kg[j] <- on; out$external_allocated_kg[j] <- bought
  }
  # Split material transactions once. Retain the same economic unit value for
  # both sources (opportunity-value convention); only purchase has cash cost.
  non <- out[!seq_len(nrow(out)) %in% oi, , drop=FALSE]
  internal <- out[oi, ,drop=FALSE]; purchase <- internal
  internal$quantity <- internal$internal_allocated_kg; internal$resource_use <- "on_farm"; internal$cash_cost_share <- 0
  purchase$quantity <- purchase$external_allocated_kg; purchase$resource_use <- "purchase"; purchase$cash_cost_share <- 1
  q0 <- out$quantity[oi]; frac <- ifelse(q0 > 0, internal$quantity/q0,0)
  internal$baseline_quantity <- internal$baseline_quantity*frac; purchase$baseline_quantity <- purchase$baseline_quantity*(1-frac)
  internal$external_allocated_kg <- 0; purchase$internal_allocated_kg <- 0
  internal <- internal[internal$quantity > 0,,drop=FALSE]; purchase <- purchase[purchase$quantity > 0,,drop=FALSE]
  list(rows=bind_rows(non,internal,purchase), allocation=alloc)
}

# Match the fertilizer LABOR row to the material it actually services.
# Group keys include module (existing vs additional), enterprise, parcel,
# phase and year; application follows all material, preparation only internal.
fc_fert_group <- function(e) paste(e$module_id,e$enterprise_id,e$parcel_id,e$production_cycle,e$year,sep="|")
fc_fert_match <- function(selector, ids, cats) {
  if (selector == "all_organic") return(grepl("^organic",cats))
  if (selector == "all_mineral") return(cats == "mineral")
  if (selector == "") stop("Fertilizer labor row must specify fertilizer_id or all_organic/all_mineral.")
  ids == selector
}
fc_adjust_fert_labor <- function(e, reference, cat, rules, sc) {
  f <- fc_fert_rows(e,cat); b <- fc_fert_rows(reference,cat)
  if (!nrow(f) && !any(e$fertilizer_labor_role %in% c("preparation","application"))) return(list(rows=e,diagnostics=data.frame()))
  fg <- fc_fert_group(f); bg <- fc_fert_group(b); eg <- fc_fert_group(e)
  li <- which(e$input=="labor" & e$fertilizer_labor_role %in% c("preparation","application"))
  coverage_p <- rep(0L,nrow(f)); coverage_a <- rep(0L,nrow(f)); diag <- list(); extras <- list()
  prep_rate <- fc_amount(rules,"preparation_handling_days_per_kg_on_farm")
  app_rate <- fc_amount(rules,"application_days_per_kg_total")
  mineral_rate <- sc$mineral_application_days_per_kg
  # Prefer a profile-specific reference mineral application rate, where known.
  if (is.null(mineral_rate)) {
    y <- 5L # mature reference coffee schedules are stable at year 5
    bm <- b[b$enterprise_id=="coffee" & b$fert_category=="mineral" & b$year==y & b$production_cycle=="growth_maintenance",,drop=FALSE]
    lm <- reference[reference$enterprise_id=="coffee" & reference$fertilizer_labor_role=="application" & reference$fertilizer_id=="all_mineral" & reference$year==y & reference$production_cycle=="growth_maintenance",,drop=FALSE]
    mineral_rate <- if (sum(bm$quantity)>0 && sum(lm$quantity)>0) sum(lm$quantity)/sum(bm$quantity) else app_rate
  }
  for (i in li) {
    role <- e$fertilizer_labor_role[i]; selector <- e$fertilizer_id[i]
    z <- which(fg==eg[i]); zz <- which(bg==eg[i])
    z <- z[fc_fert_match(selector,f$fertilizer_id[z],f$fert_category[z])]
    zz <- zz[fc_fert_match(selector,b$fertilizer_id[zz],b$fert_category[zz])]
    if (role=="preparation") {
      z <- z[f$resource_use[z]=="on_farm" & f$is_organic[z]]; zz <- zz[b$resource_use[zz]=="on_farm" & b$is_organic[zz]]
      coverage_p[z] <- coverage_p[z]+1L
    } else coverage_a[z] <- coverage_a[z]+1L
    if (length(unique(fc_key(f$unit[z])))>1L || length(unique(fc_key(b$unit[zz])))>1L) stop("Use separate fertilizer labor tags for different physical units: ",e$row_uid[i])
    refmass <- sum(b$quantity[zz]); mass <- sum(f$quantity[z]); old <- e$quantity[i]
    # Preserve reference labor days when source/mass unchanged; scale to actual
    # supplied quantity. For new demand without a reference use rule rate.
    if (mass<=0) new <- 0 else if (refmass>0) new <- old*mass/refmass else {
      rate <- if (role=="preparation") prep_rate else if (selector=="all_mineral" || (length(z) && all(f$fert_category[z]=="mineral"))) mineral_rate else app_rate
      fc_nonneg(rate,paste("Labor coefficient for", e$row_uid[i])); new <- mass*rate
    }
    e$quantity[i] <- new
    diag[[length(diag)+1L]] <- data.frame(row_uid=e$row_uid[i],year=e$year[i],parcel_id=e$parcel_id[i],enterprise_id=e$enterprise_id[i],module_id=e$module_id[i],role=role,reference_mass=refmass,scenario_mass=mass,reference_days=old,adjusted_days=new)
  }
  if (any(coverage_p>1L) || any(coverage_a>1L)) stop("Overlapping fertilizer labor tags would double-count preparation/application. Use one matching row per product, phase and enterprise.")
  # Add missing role ONLY for unmatched material, e.g. newly internally sourced
  # cacao fertilizer or a new replacement program. Existing generic labor is
  # not inferred: users must tag fertilizer tasks to prevent double counting.
  for (role in c("preparation","application")) {
    z <- if (role=="preparation") which(coverage_p==0L & f$is_organic & f$resource_use=="on_farm") else which(coverage_a==0L)
    if (!length(z)) next
    groups <- split(z,paste(fg[z],f$fertilizer_id[z],sep="|"))
    for (j in groups) {
      a <- f[j[1],,drop=FALSE]; mass <- sum(f$quantity[j]);
      # Non-kg liquid applications require an explicit activity row rather
      # than applying a mass coefficient to litres.
      if (fc_key(a$unit) != "lcu_kg") stop("Provide explicit tagged application labor for non-kg fertilizer: ", a$row_uid)
      rate <- if (role=="preparation") prep_rate else if (a$fert_category=="mineral") mineral_rate else app_rate
      fc_nonneg(rate,paste(role,"labor rate for",a$fertilizer_id))
      if (mass*rate==0) next
      x <- fc_generated(a$module_id,a$account_id,a$enterprise_id,a$parcel_id,a$type,a$production_cycle,"labor",paste0("fertilizer_",role,"_generated"),a$fertilizer_id,"LCU/day","day/farm",a$year,mass*rate,resource_use="fam_hire",labor_group=if (a$production_cycle=="crop_establishment") "establishment" else "cultivation",fertilizer_id=a$fertilizer_id,role=role,source_id="FINCAF_RESOURCE")
      extras[[length(extras)+1L]] <- x
      diag[[length(diag)+1L]] <- data.frame(row_uid=x$row_uid,year=a$year,parcel_id=a$parcel_id,enterprise_id=a$enterprise_id,module_id=a$module_id,role=role,reference_mass=0,scenario_mass=mass,reference_days=0,adjusted_days=mass*rate)
    }
  }
  list(rows=bind_rows(e,bind_rows(extras)),diagnostics=bind_rows(diag))
}

# 6. Nitrogen and density responses ------------------------------------------
fc_nutrients <- function(e, cat) {
  f <- fc_fert_rows(e,cat)
  if (!nrow(f)) return(data.frame(year=integer(),parcel_id=character(),enterprise_id=character(),module_id=character(),fertilizer_id=character(),quantity=numeric(),total_N_kg=numeric(),effective_N_kg=numeric(),P2O5_kg=numeric(),K2O_kg=numeric()))
  ix <- match(f$fertilizer_id,cat$fertilizer_id); q <- f$quantity
  # Never treat a litre as a kilogram. Unknown contents stay NA, not zero.
  q[fc_key(f$unit)!="lcu_kg"] <- NA_real_
  data.frame(year=f$year,parcel_id=f$parcel_id,enterprise_id=f$enterprise_id,module_id=f$module_id,fertilizer_id=f$fertilizer_id,quantity=f$quantity,quantity_unit=f$unit_quantity,
    total_N_kg=q*cat$n_fraction[ix],effective_N_kg=q*cat$n_fraction[ix]*cat$n_availability_fraction[ix],P2O5_kg=q*cat$p2o5_fraction[ix],K2O_kg=q*cat$k2o_fraction[ix])
}
fc_n_year <- function(e, cat, sc) {
  z <- fc_nutrients(e,cat); z <- z[z$enterprise_id=="coffee" & z$parcel_id=="coffee_parcel" & z$module_id %in% c("profile","fertilizer_scenario"),,drop=FALSE]
  vapply(0:sc$horizon_years,function(y) sum(z$effective_N_kg[z$year==y])/sc$area_ha,numeric(1))
}
fc_density_multiplier <- function(meta,sc,base,target) {
  if (!isTRUE(sc$enable_density_yield_response) || abs(target-base)<1e-12) return(1)
  lo <- sc$coffee_density_response_min %||% fc_amount(meta,"coffee_density_response_min")
  hi <- sc$coffee_density_response_max %||% fc_amount(meta,"coffee_density_response_max")
  if (!is.finite(lo) || !is.finite(hi) || !(lo<base && base<hi)) stop("Density response requires finite bounds straddling baseline density.")
  td <- max(lo,min(hi,target)); span <- sc$coffee_density_yield_max_change
  max(0,if (td>base) 1+span*(td-base)/(hi-base) else 1-span*(base-td)/(base-lo))
}
fc_responses <- function(e, reference, book, meta, eba_meta, cat, sc, base_density, target_density) {
  yr <- 0:sc$horizon_years
  nb <- fc_n_year(reference,cat,sc); ns <- fc_n_year(e,cat,sc)
  cover <- rep(0,length(yr))
  if (length(setdiff(names(sc$n_fixation_overrides),sc$include_cover_crops))) stop("N fixation overrides require selected cover crop modules.")
  for (id in sc$include_cover_crops) {
    m <- fc_meta_module(eba_meta,id); nf <- fc_pick(sc$n_fixation_overrides,id,fc_amount(m,"n_fixed_kgn_ha_yr"))
    if (!is.finite(nf) || nf==0) next
    nav <- fc_amount(m,"n_availability_fraction"); fc_fraction(nav,paste(id,"N availability"))
    cover[yr>=1] <- cover[yr>=1]+nf*nav*fc_pick(sc$eba_module_scales,id,1)
  }
  mult <- rep(1,length(yr)); yb <- ys <- rep(NA_real_,length(yr))
  if (isTRUE(sc$enable_n_yield_response)) {
    rc <- sc$n_response_class_override %||% fc_get(meta,"n_response_class","")
    if (!nzchar(rc)) stop("No calibrated N response for this shade class (including full sun). Disable response or explicitly provide a justified class in Yield_response_reference.")
    r <- fc_one(book("Yield_response_reference"),"response_class",rc,"Yield_response_reference")
    n0<-fc_amount(r,"reference_n0_kgn_ha"); nh<-fc_amount(r,"reference_nhigh_kgn_ha"); y0<-fc_amount(r,"reference_y0_kg_parchment_ha"); yh<-fc_amount(r,"reference_yhigh_kg_parchment_ha")
    if (any(!is.finite(c(n0,nh,y0,yh))) || nh<=n0 || any(!is.finite(nb)) || any(!is.finite(ns))) stop("N response requires valid anchors and known effective N for active coffee fertilizer products.")
    b <- (yh-y0)/(nh-n0); a <- y0-b*n0
    yb <- a+b*nb; ys <- a+b*(ns+cover)
    mult <- pmin(sc$n_yield_mult_max,pmax(sc$n_yield_mult_min,ifelse(yb>0,ys/yb,1)))
  }
  dm <- fc_density_multiplier(meta,sc,base_density,target_density)
  cy <- e$enterprise_id=="coffee" & e$parcel_id=="coffee_parcel" & e$module_id=="profile"
  # Only coffee income and designated coffee yield-driven costs respond.
  idx <- cy & ((e$type=="income" & e$product=="cafe_arabica") | (e$type!="income" & e$scaling_driver=="yield"))
  e$quantity[idx] <- e$quantity[idx]*dm*mult[match(e$year[idx],yr)]
  getyield <- function(x) vapply(yr,function(y) sum(x$quantity[x$year==y & x$enterprise_id=="coffee" & x$type=="income" & x$product=="cafe_arabica"])/sc$area_ha,numeric(1))
  basey <- getyield(reference); sceny <- getyield(e)
  list(rows=e,density_mult=dm,n_response_table=data.frame(year=yr,n_eff_base=nb,n_eff_scen=ns+cover,n_eff_fertilizer_scen=ns,n_eff_cover_crop=cover,y_base_hat=yb,y_scen_hat=ys,n_yield_mult=mult),
    yield_scale_table=data.frame(year=yr,base_yield=basey,scen_yield=sceny,coffee_yield_mult=ifelse(basey>0,sceny/basey,1)))
}

# 7. Land, local prices, marketed shares and cash/economic accounting ---------
append_land_tenure_rows <- function(e, mode, price_lcu_ha, sc, parcel, area) {
  if (mode == "none" || price_lcu_ha == 0) return(e)
  yrs <- if (mode=="purchase") c(0L,sc$horizon_years) else seq_len(sc$horizon_years)
  out <- lapply(yrs,function(y) {
    terminal <- mode=="purchase" && y==sc$horizon_years
    acquisition <- mode=="purchase" && y==0
    typ <- if (acquisition) "investment_cost" else if (terminal) "income" else "fixed_cost"
    desc <- if (acquisition) "land_acquisition" else if (terminal) "land_terminal_asset_value" else if (mode=="opportunity") "land_opportunity_cost" else "land_rental_cost"
    x <- fc_generated("land_tenure","land", "land",parcel,typ,"user_scenario","land",desc,if (terminal) "land_terminal_asset_value" else "land_service",
      "LCU/ha","ha/farm",y,area,unit_value=price_lcu_ha*(if (terminal) sc$land_purchase_terminal_value_fraction else 1),
      resource_use=if (mode=="opportunity") "on_farm" else "purchase",market_form=if (terminal) "land_asset" else "")
    x$cash_cost_share <- if (mode=="opportunity") 0 else 1
    x
  })
  bind_rows(e,bind_rows(out))
}
fc_lookup_context <- function(tbl,id_col,id,match_col,value,table_name) {
  z <- tbl[fc_key(tbl[[id_col]])==fc_key(id) & fc_key(tbl[[match_col]])==fc_key(value),,drop=FALSE]
  if (nrow(z)>1) stop("Duplicate context key in ",table_name,": ",id," / ",value)
  z
}
fc_context_country <- function(row,sc,table_name) {
  country <- fc_get(row,"country","")
  if (nzchar(country) && !is.null(sc$country) && fc_key(country)!=fc_key(sc$country)) stop("Selected ",table_name," country differs from scenario country: ",country," vs ",sc$country)
}
fc_price_and_share <- function(e, book, meta, crop_meta, cat, sc, check_only=FALSE) {
  lc <- book("Labor_context"); pc <- book("Fertilizer_price_context"); shares <- book("Marketed_share")
  lc_id <- sc$labor_context_id %||% fc_get(meta,"labor_context_id","")
  pc_id <- sc$price_context_id %||% fc_get(meta,"price_context_id","")
  crop_lc <- sc$crop_parcel_labor_context_id %||% (if (nrow(crop_meta)) fc_get(crop_meta,"labor_context_id",lc_id) else lc_id)
  crop_pc <- sc$crop_parcel_price_context_id %||% pc_id
  e$labor_context_id <- ifelse(e$parcel_id=="crop_parcel",crop_lc,lc_id)
  e$price_context_id <- ifelse(e$parcel_id=="crop_parcel",crop_pc,pc_id)
  # Selected context IDs must not silently mix national currencies. Workbook
  # has country/region but no ISO currency column, so the user must verify
  # that all row-level valuations are in the declared run currency.
  countries <- c(fc_get(meta,"country",""),if(nrow(crop_meta)) fc_get(crop_meta,"country","") else "",
    fc_text(lc$country[fc_key(lc$labor_context_id)%in%fc_key(c(lc_id,crop_lc))]),
    fc_text(pc$country[fc_key(pc$price_context_id)%in%fc_key(c(pc_id,crop_pc))]), sc$country %||% "")
  countries <- unique(fc_key(countries)); countries <- countries[nzchar(countries)]
  if (length(countries)>1L) stop("Selected profile/contexts identify different countries; one currency context per scenario is required. Check country labels and prices.")
  e$price_source_used <- ifelse(is.finite(e$unit_value),"parameter_row","")
  e$paid_share_proxy <- e$family_share_proxy <- e$wage_context_lcu_day <- rep(NA_real_,nrow(e))
  e$marketed_share <- rep(NA_real_,nrow(e)); e$marketed_share[e$type!="income"] <- 1
  issues <- list(); used <- character(0)
  add_issue <- function(i,field,note) {
    issues[[length(issues)+1L]] <<- data.frame(row_uid=e$row_uid[i],sheet=e$source_sheet[i],account_id=e$account_id[i],enterprise_id=e$enterprise_id[i],product=e$product[i],unit=e$unit[i],field=field,issue=note,stringsAsFactors=FALSE)
  }
  active <- which(e$quantity>0)
  # Generic income override by product is allowed only if its price basis is
  # unique. Use account::product::market_form or product::market_form otherwise.
  income_idx <- active[e$type[active]=="income"]
  for (p in intersect(names(sc$price_override_named),unique(e$product[income_idx]))) {
    j <- income_idx[e$product[income_idx]==p]
    if (length(unique(paste(e$market_form[j],fc_key(e$unit[j]))))>1) stop("Price override for '",p,"' is ambiguous across product forms/units. Use product::market_form or account::product::market_form.")
  }
  for (i in active) {
    is_income <- e$type[i]=="income"; is_fert <- e$input[i]=="fertilizer" && !is_income
    if (!nzchar(e$unit[i]) || !nzchar(e$unit_quantity[i])) add_issue(i,"unit / unit_quantity","Specify the physical and monetary unit for active quantity.")
    if (is_income) {
      if (!nzchar(e$product[i]) || !nzchar(e$market_form[i])) add_issue(i,"product / market_form","Specify an output product and market form.")
      if (e$enterprise_id[i]=="coffee" && e$product[i]=="cafe_arabica") {
        mf <- fc_key(fc_get(meta,"market_form",""))
        if (!nzchar(mf) || e$market_form[i]!=mf) add_issue(i,"market_form","Coffee output must match Profile_metadata market form. No automatic mass or price conversion.")
        if (fc_key(e$unit[i])!="lcu_kg" || !grepl("^kg(_|$)",fc_key(e$unit_quantity[i]))) add_issue(i,"coffee price/quantity unit","Use LCU/kg of the specified coffee market form and kg physical quantities.")
      }
      if (e$module_id[i]=="land_tenure" || e$account_id[i]=="tree_salvage") e$marketed_share[i] <- 1 else {
        ov <- if (e$parcel_id[i]=="crop_parcel") sc$crop_parcel_marketed_share_overrides else sc$marketed_share_overrides
        key <- c(paste(e$account_id[i],e$product[i],sep="::"),paste(e$module_id[i],e$product[i],sep="::"),e$product[i])
        v <- fc_pick(ov,key,NA_real_)
        if (!is.finite(v)) {
          z <- shares[fc_key(shares$account_id)==fc_key(e$account_id[i]) & fc_key(shares$product)==e$product[i],,drop=FALSE]
          if (!nrow(z) && e$account_id[i]!="additional_eba" && e$module_id[i]!="profile" && e$parcel_id[i]!="crop_parcel") z <- shares[fc_key(shares$account_id)=="additional_eba" & fc_key(shares$product)==e$product[i],,drop=FALSE]
          if (nrow(z)>1L) stop("Duplicate Marketed_share for account/product: ",e$account_id[i]," / ",e$product[i])
          v <- fc_amount(z,"default_marketed_share")
        }
        if (!is.finite(v) && isTRUE(sc$illustrative_demo)) v <- 0.5
        if (!is.finite(v) || v<0 || v>1) add_issue(i,"marketed_share","Enter a fraction SOLD (0-1), in Marketed_share or the master override.") else e$marketed_share[i] <- v
      }
      k <- c(paste(e$account_id[i],e$product[i],e$market_form[i],sep="::"),paste(e$product[i],e$market_form[i],sep="::"),e$product[i])
      v <- fc_pick(sc$price_override_named,k,NA_real_)
      if (is.finite(v) && e$module_id[i]!="land_tenure" && e$account_id[i]!="tree_salvage") { e$unit_value[i]<-v; e$price_source_used[i]<-"income_override" }
    } else if (e$input[i]=="labor" && e$resource_use[i]=="fam_hire") {
      z <- fc_lookup_context(lc,"labor_context_id",e$labor_context_id[i],"activity_group",e$labor_group[i],"Labor_context")
      fc_context_country(z,sc,"Labor_context")
      wage<-fc_amount(z,"wage_lcu_day"); paid<-fc_amount(z,"paid_share"); family<-fc_amount(z,"family_share")
      if (isTRUE(sc$illustrative_demo)) { if (!is.finite(wage)) wage<-100; if (!is.finite(paid) && !is.finite(family)) {paid<-0.5;family<-0.5} }
      if (!is.finite(paid) || !is.finite(family) || paid<0 || family<0 || paid>1 || family>1 || abs(paid+family-1)>1e-8) {
        add_issue(i,"Labor_context paid_share / family_share",paste("Enter both fractions summing to one for",e$labor_context_id[i],e$labor_group[i]))
      } else {e$paid_share_proxy[i]<-paid;e$family_share_proxy[i]<-family}
      e$wage_context_lcu_day[i]<-wage
      if (isTRUE(sc$use_labor_context_wage)) {
        if (!is.finite(wage) || wage<0) {
          add_issue(i,"Labor_context wage_lcu_day",paste("Enter local daily wage for",e$labor_context_id[i],e$labor_group[i]))
        } else {e$unit_value[i]<-wage;e$price_source_used[i]<-"labor_context"}
      }
    } else {
      # Inputs can have the same product as an income row (e.g. seedlings,
      # honey equipment); never reuse commodity sales prices as input prices.
      kval <- c(e$row_uid[i],paste(e$source_sheet[i],e$source_row[i],sep="::"),paste(e$input[i],e$product[i],e$unit[i],sep="::"),paste(e$product[i],e$unit[i],sep="::"))
      if (is_fert) kval <- c(kval,e$fertilizer_id[i])
      v <- fc_pick(sc$input_price_override_named,kval,NA_real_)
      if (is.finite(v) && e$module_id[i]!="land_tenure") {e$unit_value[i]<-v;e$price_source_used[i]<-"input_override"} else if (is_fert) {
        fid<-e$fertilizer_id[i]
        if (sc$fertilizer_price_source=="catalogue") {
          if (fc_key(e$unit[i])!="lcu_kg") add_issue(i,"fertilizer price unit","Catalogue prices are per kg only.") else {
            v<-cat$reference_price_lcu_kg[match(fid,cat$fertilizer_id)];e$unit_value[i]<-v;e$price_source_used[i]<-"catalogue_explicit"
          }
        } else if (sc$fertilizer_price_source=="local_context") {
          z<-fc_lookup_context(pc,"price_context_id",e$price_context_id[i],"product",fid,"Fertilizer_price_context")
          fc_context_country(z,sc,"Fertilizer_price_context")
          v<-fc_amount(z,"local_price")
          if (is.finite(v)) {
            if (fc_key(fc_get(z,"unit",""))!=fc_key(e$unit[i])) add_issue(i,"fertilizer price unit","Context price unit differs from activity unit.") else {e$unit_value[i]<-v;e$price_source_used[i]<-"local_fertilizer_context"}
          }
          # Explicit row prices in the same declared currency are acceptable
          # if local context is blank. No automatic catalogue/national fallback.
        }
      }
    }
    if (!is.finite(e$unit_value[i]) && isTRUE(sc$illustrative_demo)) {
      # Arbitrary test valuations, not estimates of costs or actual prices.
      e$unit_value[i]<-if (is_income) 10 else if(e$input[i]=="labor") 100 else 1
      e$price_source_used[i]<-"ILLUSTRATIVE_TEST_ONLY"
    }
    if (!is.finite(e$unit_value[i]) || e$unit_value[i]<0) add_issue(i,"unit_value", "Supply local valuation (including own resources); explicit zero is allowed, blank is unknown.")
    if (!is_income && is.finite(e$cash_cost_share[i]) && (e$cash_cost_share[i]<0 || e$cash_cost_share[i]>1)) add_issue(i,"cash_cost_share","Enter a fraction 0-1.")
    if (!is_income && !e$resource_use[i]%in%c("purchase","on_farm","fam_hire") && !is.finite(e$cash_cost_share[i])) add_issue(i,"resource_use","Specify purchase/on_farm/fam_hire or explicit cash cost share.")
  }
  report <- bind_rows(issues)
  if (nrow(report)) report <- distinct(report)
  # Coffee-only premium, after local price overrides.
  j <- e$enterprise_id=="coffee" & e$type=="income" & e$product=="cafe_arabica" & e$quantity>0
  e$unit_value[j] <- e$unit_value[j]*(1+sc$coffee_price_premium_pct)
  list(rows=e,issues=report)
}

apply_resource_accounting <- function(e) {
  # Zero quantities carry zero value even when their inactive price is blank.
  # All positive rows were explicitly validated before this routine.
  active <- e$quantity>0
  g <- numeric(nrow(e)); g[active] <- e$quantity[active]*e$unit_value[active]
  cash_share <- ifelse(is.finite(e$cash_cost_share),e$cash_cost_share,1)
  cash_share[e$resource_use=="on_farm"] <- ifelse(is.finite(e$cash_cost_share[e$resource_use=="on_farm"]),e$cash_cost_share[e$resource_use=="on_farm"],0)
  fam <- e$resource_use=="fam_hire" & e$input=="labor" & e$type!="income" & active
  cash_share[fam] <- e$paid_share_proxy[fam]
  cash_share[e$input=="land" & e$description=="land_opportunity_cost"] <- 0
  family <- numeric(nrow(e)); family[fam] <- e$family_share_proxy[fam]
  inc <- e$type=="income"
  sold <- ifelse(active & inc,e$marketed_share,0)
  e$gross_value_lcu <- g
  e$cash_share_used <- ifelse(inc,NA_real_,cash_share)
  e$family_share_used <- ifelse(inc,NA_real_,family)
  e$economic_cost_lcu <- ifelse(inc,0,g)
  e$cash_cost_lcu <- ifelse(inc,0,g*cash_share)
  e$family_opportunity_cost_lcu <- ifelse(fam,g*family,0)
  e$paid_labor_cost_lcu <- ifelse(fam,g*cash_share,0)
  e$economic_income_lcu <- ifelse(inc,g,0)
  e$cash_income_lcu <- ifelse(inc,g*sold,0)
  e$retained_value_lcu <- e$economic_income_lcu-e$cash_income_lcu
  e$income_lcu <- e$economic_income_lcu; e$total_lcu <- g
  e
}

# 8. Financial calculations ---------------------------------------------------
# Financing is a separate cashflow layer; economic accounts are unlevered.
compute_financing <- function(net_before, interest_rate) {
  bal<-0; interest<-numeric(length(net_before)); closing<-interest
  for (i in seq_along(net_before)) {
    interest[i]<-bal*interest_rate; bal_after_interest<-bal+interest[i]
    if (net_before[i]>=0) bal<-bal_after_interest-min(bal_after_interest,net_before[i]) else bal<-bal_after_interest-net_before[i]
    closing[i]<-bal
  }
  data.frame(cost_of_financing_lcu=interest,implicit_deficit_balance_lcu=closing)
}
compute_transition_loan <- function(total_cost_by_year, interest_rate, basis_years, start_year, horizon_years, years) {
  # Principal = gross cash cost in selected basis years, not the net gap.
  principal<-sum(total_cost_by_year$total_cost_lcu[total_cost_by_year$year%in%basis_years])
  sched<-data.frame(year=years,loan_lcu=0,loan_principal_repayment_lcu=0,loan_interest_lcu=0,loan_balance_start_lcu=0,loan_balance_end_lcu=0)
  if (principal<=0) {sched$debt_service_lcu<-0;return(sched)}
  sched$loan_lcu[sched$year==0]<-principal
  principal_pay<-principal/horizon_years; bal<-principal
  repay_years<-start_year:(start_year+horizon_years-1L)
  for (i in seq_along(years)) {
    y<-years[i]
    # No interest accrues before repayment under this convention.
    sched$loan_balance_start_lcu[i]<-if(y==0) 0 else bal
    if (y%in%repay_years) {
      sched$loan_interest_lcu[i]<-bal*interest_rate
      p<-min(principal_pay,bal); if(y==tail(repay_years,1)) p<-bal
      sched$loan_principal_repayment_lcu[i]<-p; bal<-max(0,bal-p)
    }
    sched$loan_balance_end_lcu[i]<-bal
  }
  sched$debt_service_lcu<-sched$loan_interest_lcu+sched$loan_principal_repayment_lcu
  sched
}
build_cashflow <- function(econ_long,cost_col,income_col,scenario,financing=FALSE) {
  stopifnot(cost_col%in%names(econ_long),income_col%in%names(econ_long))
  years<-0:scenario$horizon_years
  # Retain all years, including years with no activity.
  by<-econ_long %>% group_by(system,year) %>% summarise(
    investment_lcu=sum(.data[[cost_col]][type=="investment_cost"]),
    variable_lcu=sum(.data[[cost_col]][type=="variable_cost"]),
    fixed_lcu=sum(.data[[cost_col]][type=="fixed_cost"]),
    income_lcu=sum(.data[[income_col]][type=="income"]),.groups="drop")
  by<-as.data.frame(by)
  by$total_cost_lcu<-by$investment_lcu+by$variable_lcu+by$fixed_lcu
  by$net_before_financing_lcu<-by$income_lcu-by$total_cost_lcu
  total<-data.frame(year=years)
  for (v in c("investment_lcu","variable_lcu","fixed_lcu","income_lcu","total_cost_lcu")) total[[v]]<-vapply(years,function(y) sum(by[[v]][by$year==y]),numeric(1))
  total$net_before_financing_lcu<-total$income_lcu-total$total_cost_lcu
  total$cost_of_financing_lcu<-total$loan_lcu<-total$loan_principal_repayment_lcu<-total$loan_interest_lcu<-total$debt_service_lcu<-rep(0,nrow(total))
  total$loan_balance_start_lcu<-total$loan_balance_end_lcu<-total$implicit_deficit_balance_lcu<-rep(0,nrow(total))
  if (financing && scenario$financing_mode=="implicit_balance") {
    tmp<-compute_financing(total$net_before_financing_lcu,scenario$interest_rate_finance)
    total$cost_of_financing_lcu<-tmp$cost_of_financing_lcu
    total$loan_interest_lcu<-total$debt_service_lcu<-tmp$cost_of_financing_lcu
    total$implicit_deficit_balance_lcu<-tmp$implicit_deficit_balance_lcu
  } else if (financing && scenario$financing_mode=="transition_loan") {
    sched<-compute_transition_loan(total,scenario$interest_rate_finance,scenario$loan_basis_years,scenario$loan_start_year,scenario$loan_horizon_years,years)
    for (v in setdiff(names(sched),"year")) total[[v]]<-sched[[v]]
    total$cost_of_financing_lcu<-total$loan_interest_lcu
  }
  total$total_cost_with_financing_lcu<-total$total_cost_lcu+total$cost_of_financing_lcu+total$loan_principal_repayment_lcu
  total$net_cashflow_lcu<-total$income_lcu+total$loan_lcu-total$total_cost_with_financing_lcu
  list(by_system=by,total=total)
}
npv_series <- function(year,value,discount_rate) sum(value/(1+discount_rate)^year)
count_sign_changes <- function(x,tolerance=1e-12) {
  z<-x[is.finite(x)&abs(x)>tolerance];if(length(z)<2) return(0L)
  sum(sign(z[-1])!=sign(z[-length(z)]))
}
irr_analysis <- function(cashflows) {
  cf<-as.numeric(cashflows)
  changes<-count_sign_changes(cf)
  if(length(cf)<2 || any(!is.finite(cf)) || all(abs(cf)<.Machine$double.eps)) return(list(value=NA_real_,status="no_valid_cashflow",root_count=0L,cashflow_sign_changes=changes))
  if(changes>1) return(list(value=NA_real_,status="multiple_roots_possible",root_count=NA_integer_,cashflow_sign_changes=changes))
  # Leading zero years do not affect IRR; removing them prevents false near-zero roots.
  cf<-cf[seq.int(which(cf!=0)[1],length(cf))]
  npv_r<-function(r) sum(cf/(1+r)^(seq_along(cf)-1))
  grid<-sort(unique(c(seq(-0.95,1,by=0.025),seq(1.25,10,by=0.25),15,20,30,50,75,100)))
  vals<-vapply(grid,npv_r,numeric(1))
  idx<-which(is.finite(vals[-1])&is.finite(vals[-length(vals)])&vals[-1]*vals[-length(vals)]<0)
  exact<-grid[is.finite(vals)&vals==0]
  # Only consider exact numerical roots when the series has both signs.
  if(changes==0) exact<-numeric(0)
  roots<-c(exact,vapply(idx,function(i) tryCatch(uniroot(npv_r,lower=grid[i],upper=grid[i+1],tol=1e-10)$root,error=function(e) NA_real_),numeric(1)))
  roots<-sort(roots[is.finite(roots)]);if(length(roots)>1) roots<-roots[c(TRUE,diff(roots)>1e-7)]
  if(!length(roots)) return(list(value=NA_real_,status=if(length(idx)) "root_solver_failed" else "no_root_in_search_range",root_count=0L,cashflow_sign_changes=changes))
  if(length(roots)>1) return(list(value=NA_real_,status="multiple_roots",root_count=length(roots),cashflow_sign_changes=changes))
  list(value=roots[1]*100,status=if(roots[1]>10) "extreme_gt_1000pct" else "valid_unique",root_count=1L,cashflow_sign_changes=changes)
}
irr_diagnostic_note <- function(status) {
  switch(status,valid_unique="One root in implemented numerical search range.",multiple_roots_possible="Multiple cashflow sign changes; IRR withheld without root search.",no_valid_cashflow="No usable cashflow series.",no_root_in_search_range="No root bracketed in -95% to 10,000%; roots outside range are not ruled out.",root_solver_failed="Root solver failed.",multiple_roots="Multiple numerical roots; no single IRR reported.",extreme_gt_1000pct="Unique root exceeds 1000%; inspect cashflow pattern.","Unrecognized status.")
}
simple_payback_year <- function(year,project_net) {
  cum<-cumsum(project_net); neg<-which(cum<0)
  if(!length(neg)) return(as.numeric(year[1]))
  idx<-which(seq_along(cum)>neg[1]&cum>=0)
  if(!length(idx)) NA_real_ else as.numeric(year[idx[1]])
}
payback_diagnostics <- function(year,project_net,payback_year) {
  basis<-"undiscounted_project_excluding_financing"; cum<-cumsum(project_net)
  if(!length(cum)||any(!is.finite(cum))) return(list(basis=basis,status="insufficient_data",reversal_year=NA_real_,note="Missing/nonfinite project cashflows."))
  if(!any(cum<0)) return(list(basis=basis,status="no_cumulative_deficit",reversal_year=NA_real_,note="No cumulative project deficit; year 0 by convention."))
  if(!is.finite(payback_year)) return(list(basis=basis,status="not_recovered",reversal_year=NA_real_,note="Initial cumulative deficit not recovered within horizon."))
  later<-which(year>payback_year&cum<0)
  if(length(later)) return(list(basis=basis,status="recovered_then_reversed",reversal_year=year[later[1]],note="First recovery occurs but a later cumulative deficit follows."))
  list(basis=basis,status="recovered",reversal_year=NA_real_,note="First recovery; no subsequent deficit within horizon.")
}
finance_summary <- function(cashflow_total,scenario,perspective=c("cash","economic"),unit_basis="ha") {
  perspective<-match.arg(perspective);cf<-cashflow_total[order(cashflow_total$year),]
  dr<-scenario$discount_rate;project_net<-cf$income_lcu-cf$total_cost_lcu
  irr_reported<-irr_analysis(cf$net_cashflow_lcu);irr_project<-irr_analysis(project_net)
  payback<-simple_payback_year(cf$year,project_net);pb<-payback_diagnostics(cf$year,project_net,payback)
  results<-data.frame(perspective=perspective,indicator=c("npv_net_cashflow","npv_project_unlevered","npv_total_cost","npv_total_benefits","transition_cost","irr_reported_cashflow","irr_project_unlevered","payback_year"),
    value=c(npv_series(cf$year,cf$net_cashflow_lcu,dr),npv_series(cf$year,project_net,dr),npv_series(cf$year,cf$total_cost_lcu,dr),npv_series(cf$year,cf$income_lcu,dr),sum(cf$total_cost_lcu[cf$year%in%scenario$loan_basis_years]),irr_reported$value,irr_project$value,payback),
    unit=c(rep(paste0(scenario$currency,"/",unit_basis),5),"%","%","year"),currency=scenario$currency)
  d<-data.frame(perspective=perspective,series=c("reported_cashflow","project_unlevered"),irr_status=c(irr_reported$status,irr_project$status),irr_root_count=c(irr_reported$root_count,irr_project$root_count),cashflow_sign_changes=c(irr_reported$cashflow_sign_changes,irr_project$cashflow_sign_changes),payback_year=payback)
  d$irr_root_search_performed<-!d$irr_status%in%c("no_valid_cashflow","multiple_roots_possible")
  d$irr_note<-vapply(d$irr_status,irr_diagnostic_note,character(1));d$payback_basis<-pb$basis;d$payback_status<-pb$status;d$payback_reversal_year<-pb$reversal_year;d$payback_note<-pb$note
  cashdiag<-data.frame(perspective=perspective,year=cf$year,project_net_lcu=project_net,cumulative_project_net_lcu=cumsum(project_net),reported_cashflow_lcu=cf$net_cashflow_lcu,cumulative_reported_cashflow_lcu=cumsum(cf$net_cashflow_lcu))
  list(results=results,diagnostics=d,cashflow_diagnostics=cashdiag)
}
transition_cost_components <- function(e,sc) {
  e %>% filter(type%in%c("investment_cost","variable_cost","fixed_cost"),year%in%sc$loan_basis_years) %>%
    group_by(parcel_id,system,enterprise_id,module_id,source_sheet,input,type) %>% summarise(cash_cost_lcu=sum(cash_cost_lcu),economic_cost_lcu=sum(economic_cost_lcu),.groups="drop") %>% arrange(desc(economic_cost_lcu))
}
initial_cash_financing_gap <- function(cashflow_cash,sc) {
  z<-cashflow_cash[cashflow_cash$year<=max(sc$loan_basis_years),,drop=FALSE]
  max(0,-min(cumsum(z$income_lcu-z$total_cost_lcu)))
}
# Convert an already-accounted farm-level table to a per-hectare reporting
# view. This is normalization, NOT another physical scaling or allocation.
fc_normalize_rows <- function(e,area,label) {
  money<-grep("_lcu$",names(e),value=TRUE)
  # Unit prices/context wages must never be rescaled; monetary amounts only.
  for (v in c(money,"quantity","baseline_quantity","internal_allocated_kg","external_allocated_kg")) if(v%in%names(e)) e[[v]]<-e[[v]]/area
  e$accounting_basis<-label
  e$quantity_reporting_unit<-paste0(sub("/(ha|farm|apiary)$","",e$unit_quantity),if(label=="per_coffee_ha") "/coffee ha" else "/crop ha")
  e
}
fc_scale_cashflow <- function(cf,area) {for(v in grep("_lcu$",names(cf),value=TRUE)) cf[[v]]<-cf[[v]]*area;cf}
fc_income_diag <- function(e) e %>% filter(type=="income",quantity>0) %>% select(any_of(c("year","parcel_id","enterprise_id","module_id","account_id","product","market_form","quantity","unit_quantity","quantity_reporting_unit","unit","unit_value","marketed_share","cash_income_lcu","economic_income_lcu","retained_value_lcu","price_source_used","source_sheet","row_uid","currency","accounting_basis")))
fc_accounts <- function(e,sc,financing=TRUE,basis="ha") {
  ca<-build_cashflow(e,"cash_cost_lcu","cash_income_lcu",sc,financing)
  ec<-build_cashflow(e,"economic_cost_lcu","economic_income_lcu",sc,FALSE)
  a<-finance_summary(ca$total,sc,"cash",basis);b<-finance_summary(ec$total,sc,"economic",basis)
  list(econ_long=e,income_diagnostics=fc_income_diag(e),cashflow_cash_total=ca$total,cashflow_economic_total=ec$total,cashflow_cash_by_system=ca$by_system,cashflow_economic_by_system=ec$by_system,
    finance_results_cash=a$results,finance_results_economic=b$results,finance_results=bind_rows(a$results,b$results),finance_diagnostics=bind_rows(a$diagnostics,b$diagnostics),finance_cashflow_diagnostics=bind_rows(a$cashflow_diagnostics,b$cashflow_diagnostics),
    land_tenure_rows=e[e$module_id=="land_tenure",,drop=FALSE],transition_cost_components=transition_cost_components(e,sc),initial_cash_financing_gap_lcu=initial_cash_financing_gap(ca$total,sc))
}

# 9. Main runner --------------------------------------------------------------
# The fully assembled activity ledger is the sole source of financial results.
# sheet_overrides: optional data frames for tests or controlled in-memory edits.
# check_only returns the required local inputs without calculating finance.
read_clean_fincaf <- function(path,scenario=fincaf_scenario(),sheet_overrides=list(),check_only=FALSE) {
  sc<-fc_validate_scenario(scenario);book<-fc_workbook(path,sheet_overrides)
  pm<-book("Profile_metadata");meta<-fc_one(pm,"profile_id",sc$profile_id,"Profile_metadata")
  sc$farm_state<-sc$farm_state%||%fc_get(meta,"default_farm_state","")
  if (!sc$farm_state%in%c("existing","renovation","new_establishment")) stop("Specify a valid farm_state in master or Profile_metadata.")
  sc$country<-sc$country%||%fc_get(meta,"country",NULL);sc$region<-sc$region%||%fc_get(meta,"region",NULL)
  if (isTRUE(sc$include_milpa)&&sc$farm_state!="new_establishment") stop("Integrated one-time MILPA is designed for new_establishment. Use an independent crop parcel for other states.")
  eba<-book("EBA_module_metadata");eba$module_id<-fc_key(eba$module_id)
  if(anyDuplicated(eba$module_id)) stop("Duplicate EBA_module_metadata module IDs.")
  cat<-fc_catalogue(book);rules<-fc_one(book("Organic_fertilizer_rules"),"profile_id",sc$profile_id,"Organic_fertilizer_rules")
  tree_ref<-fc_one(book("Tree_management_reference"),"profile_id",sc$profile_id,"Tree_management_reference")
  sel<-c(sc$include_perennials,sc$include_cover_crops,sc$include_soil_conservation,sc$include_own_ebas)
  if(anyDuplicated(sel)) stop("Select each module only once.")
  if(length(setdiff(sel,eba$module_id))) stop("Unknown EbA module: ",paste(setdiff(sel,eba$module_id),collapse=", "))
  checks<-list(EBA_perennials=sc$include_perennials,EBA_cover_crops=sc$include_cover_crops,EBA_soil_conservation=sc$include_soil_conservation,EBA_own=sc$include_own_ebas)
  for(s in names(checks)) if(any(!checks[[s]]%in%eba$module_id[eba$bundle_sheet==s])) stop("Selected module is not registered in ",s)
  if(length(setdiff(names(sc$eba_module_scales),sel))) stop("eba_module_scales may only reference selected modules. Set apiary size by hives.")
  # Compatibility is opt-in and separate from fertilizer strategy. Organic
  # management alone is not certification; no crop suitability hard gates.
  if(isTRUE(sc$enforce_organic_compatibility)&&fc_key(fc_get(meta,"production_standard",""))=="organic") {
    z<-eba[eba$module_id%in%sel,,drop=FALSE];flag<-fc_num(z$organic_compatible)
    if(any(is.na(flag)|flag!=1)) stop("Selected organic profile contains unverified/noncompatible EbA: ",paste(z$module_id[is.na(flag)|flag!=1],collapse=", "),". Verify and edit compatibility or explicitly disable this check.")
  }
  prof<-read_parameter_sheet_long(book,fc_get(meta,"parameter_sheet"),"profile",sc$profile_id)
  # Own-farm template contains one inherited compost preparation row
  # without a role tag. Recognize only that exact template activity.
  if (sc$profile_id=="OWN_FARM") {
    ownprep<-prof$input=="labor" & prof$description=="on_farm_compost_blend" & prof$fertilizer_labor_role==""
    prof$fertilizer_labor_role[ownprep]<-"preparation";prof$fertilizer_id[ownprep]<-"on_farm_compost_blend"
  }
  prof<-apply_profile_farm_state(prof,meta,sc$farm_state)
  # Own profile income form can be specified in metadata and row; require both
  # to agree. Custom additional rows must identify actual enterprises.
  comps<-fc_existing_components(prof,book,meta,eba,sc);e<-comps$rows
  if(sc$profile_id=="OWN_FARM" && !any(e$enterprise_id=="coffee" & e$type=="income" & is.finite(e$quantity)&e$quantity>0)) stop("Cafe_own has no positive coffee yield schedule. Complete the template and metadata first.")
  farm<-read_parameter_sheet_long(book,"Farm_parameter","farm_setup","farm_setup")
  gate<- (farm$activation_rule=="new_establishment_only" & sc$farm_state=="new_establishment") | (farm$activation_rule=="technical_assistance" & isTRUE(sc$include_technical_assistance))
  e<-bind_rows(e,farm[gate,,drop=FALSE])
  if(isTRUE(sc$include_milpa)) e<-bind_rows(e,read_parameter_sheet_long(book,"MILPA_parameter","integrated_milpa","integrated_milpa"))
  if(isTRUE(sc$include_apiculture)) e<-bind_rows(e,read_parameter_sheet_long(book,"Apiculture_parameter","apiculture","additional_eba"))
  for(id in sel) {
    account<-if(id%in%sc$include_own_ebas) id else "additional_eba"
    e<-bind_rows(e,fc_module(book,eba,id,account,fc_pick(sc$eba_module_scales,id,1)))
  }
  crop_meta<-book("Crop_parcel_metadata")[0,,drop=FALSE]
  if(sc$crop_parcel_profile!="none") {
    crop_meta<-fc_one(book("Crop_parcel_metadata"),"parcel_profile_id",sc$crop_parcel_profile,"Crop_parcel_metadata")
    x<-read_parameter_sheet_long(book,fc_get(crop_meta,"parameter_sheet"),sc$crop_parcel_profile,sc$crop_parcel_profile)
    if(any(x$parcel_id!="crop_parcel")) stop("Independent crop parcel activity rows must use parcel_id = crop_parcel.")
    e<-bind_rows(e,x)
  }
  # Preserve complete 0:20 schedules for state/maturity and conditional
  # harvest calculations, then apply the selected finite analysis horizon.
  base_density<-fc_amount(meta,"coffee_density_base_plants_ha");fc_nonneg(base_density,"Profile_metadata coffee density");if(base_density<=0) stop("Baseline coffee density must be positive.")
  target_density<-sc$coffee_density_target%||%base_density;if(target_density<=0) stop("Target coffee density must be positive.")
  # Check the profile planting row is consistent with the metadata whenever
  # a reference planting schedule exists. Existing state has already gated it.
  rawprof<-read_parameter_sheet_long(book,fc_get(meta,"parameter_sheet"),"profile",sc$profile_id)
  planted<-fc_initial_plant_count(rawprof[rawprof$enterprise_id=="coffee",,drop=FALSE])
  if(planted>0 && abs(planted-base_density)>1e-7) stop("Coffee planting schedule and Profile_metadata density disagree. Reconcile before running.")
  # Optional explicit removal labor only in renovation (never automatic clearing).
  if(sc$farm_state=="renovation" && !is.null(sc$coffee_removal_days_per_plant) && sc$coffee_removal_days_per_plant>0) {
    e<-bind_rows(e,fc_generated("coffee_renovation",sc$profile_id,"coffee","coffee_parcel","investment_cost","crop_establishment","labor","old_coffee_plant_removal","cafe_arabica","LCU/day","day/ha",1,base_density*sc$coffee_removal_days_per_plant,resource_use="fam_hire",labor_group="establishment",basis="coffee_hectare"))
  }
  # Reference before counterfactual density, N, or tree-management changes;
  # retain actual state and module sizes; later used for coffee N baseline.
  reference<-e[e$year<=sc$horizon_years,,drop=FALSE];fc_validate_quantities(reference)
  reference<-fc_area_scale(reference,sc)
  tree<-fc_tree_management(e,book,meta,eba,tree_ref,comps$ref_woody,sc);e<-tree$rows
  tree$accounting$existing_productive_stems_ha<-sum(comps$stock$starting_count_ha)
  tree$accounting$total_productive_stems_ha<-tree$accounting$existing_productive_stems_ha+tree$accounting$productive_perennial_stems_ha
  e<-e[e$year<=sc$horizon_years,,drop=FALSE]
  fc_validate_quantities(e)
  if(sc$farm_state=="new_establishment" && comps$ref_woody>0 && tree$accounting$total_shade_tree_stems_ha==0) fc_warn("New establishment has no retained or newly selected woody shade; reference typology is descriptive, not an automatically planted canopy.")
  j<-e$enterprise_id=="coffee" & e$module_id=="profile" & e$scaling_driver=="coffee"
  e$quantity[j]<-e$quantity[j]*(target_density/base_density)^e$scaling_elasticity[j]
  j<-e$enterprise_id=="coffee" & e$module_id=="profile" & e$scaling_driver=="tree"
  e$quantity[j]<-e$quantity[j]*tree$accounting$shade_management_scale^e$scaling_elasticity[j]
  # Labor/material reference for scaling, after tree and density controls,
  # before fertilizer counterfactual and shared resource allocation.
  labor_ref<-fc_area_scale(e,sc)
  e<-fc_fertilizer_program(e,sc,cat)
  e<-fc_area_scale(e,sc)
  fc_validate_quantities(e)
  allocated<-fc_allocate_organic(e,sc,cat,rules,book("Farm_organic_supply"));e<-allocated$rows
  labor<-fc_adjust_fert_labor(e,labor_ref,cat,rules,sc);e<-labor$rows
  response<-fc_responses(e,reference,book,meta,eba,cat,sc,base_density,target_density);e<-response$rows
  # Baseline and low intensity both = 1. No direct labor-yield response.
  intensity<-switch(sc$labor_intensity,baseline=1,low=1,mid=1+sc$labor_intensity_step,high=1+2*sc$labor_intensity_step)
  e$quantity[e$input=="labor"]<-e$quantity[e$input=="labor"]*intensity
  e<-append_land_tenure_rows(e,sc$coffee_land_mode,sc$coffee_land_price_lcu_ha,sc,"coffee_parcel",sc$area_ha)
  if(sc$crop_parcel_profile!="none") e<-append_land_tenure_rows(e,sc$crop_parcel_land_mode,sc$crop_parcel_land_price_lcu_ha,sc,"crop_parcel",sc$crop_parcel_area_ha)
  # bind_rows may introduce NA into columns added after physical assembly;
  # scenario rows are absolute farm quantities and have no allocation split.
  for(v in c("internal_allocated_kg","external_allocated_kg")) {if(!v%in%names(e)) e[[v]]<-0;e[[v]][is.na(e[[v]])]<-0}
  e$currency<-sc$currency;e$accounting_basis<-"farm_absolute";e$quantity_reporting_unit<-paste0(sub("/(ha|farm|apiary)$","",e$unit_quantity),"/farm");e$illustrative_demo<-isTRUE(sc$illustrative_demo)
  fc_validate_quantities(e)
  # Check active income output exists for selected custom/standalone crop
  # parcels, except zero-scale EbA interventions with no commercial output.
  if(sc$crop_parcel_profile!="none" && !any(e$parcel_id=="crop_parcel" & e$type=="income" & e$quantity>0)) fc_warn("Selected crop parcel has no positive output inside this horizon; check its crop/fallow or own schedule.")
  prices<-fc_price_and_share(e,book,meta,crop_meta,cat,sc,check_only)
  if(isTRUE(check_only)) return(list(scenario=sc,issues=prices$issues,activity_requirements=prices$rows %>% filter(quantity>0) %>% select(any_of(c("row_uid","source_sheet","source_row","enterprise_id","account_id","parcel_id","product","description","unit","unit_quantity","market_form","unit_value","marketed_share","resource_use","labor_group","price_source_used"))) %>% distinct()))
  if(nrow(prices$issues)) {
    q<-prices$issues
    msg<-paste0(q$row_uid," [",q$field,"] ",q$issue)
    stop("Local parameter inputs incomplete (",nrow(q)," distinct issues). No financial results calculated. Run fincaf_input_check() for the complete table.\n",paste(head(msg,30),collapse="\n"),if(nrow(q)>30) "\n...",call.=FALSE)
  }
  e<-apply_resource_accounting(prices$rows)
  if(any(!is.finite(e$cash_cost_lcu)|!is.finite(e$economic_cost_lcu)|!is.finite(e$cash_income_lcu)|!is.finite(e$economic_income_lcu))) stop("Nonfinite accounting values after validation.")
  # Whole farm is the canonical ledger. Finance is applied once to it. The
  # Coffee-side per-ha view is a separately financed comparator, not an
  # extra debt added to the combined farm. Farm-level apiary allocated to the
  # coffee-side reporting view without altering its actual physical size.
  farm_account<-fc_accounts(e,sc,TRUE,"farm")
  coffee_farm<-e[e$parcel_id!="crop_parcel",,drop=FALSE]
  coffee<-fc_accounts(fc_normalize_rows(coffee_farm,sc$area_ha,"per_coffee_ha"),sc,TRUE,"ha")
  crop<-NULL
  if(sc$crop_parcel_profile!="none") {
    cr<-e[e$parcel_id=="crop_parcel",,drop=FALSE]
    crop<-fc_accounts(fc_normalize_rows(cr,sc$crop_parcel_area_ha,"per_crop_parcel_ha"),sc,FALSE,"ha")
    crop$profile<-sc$crop_parcel_profile;crop$source_sheet<-fc_get(crop_meta,"parameter_sheet");crop$area_ha<-sc$crop_parcel_area_ha
    crop$cashflow_cash_per_ha<-crop$cashflow_cash_total;crop$cashflow_economic_per_ha<-crop$cashflow_economic_total
    crop$cashflow_cash_parcel<-fc_scale_cashflow(crop$cashflow_cash_total,sc$crop_parcel_area_ha);crop$cashflow_economic_parcel<-fc_scale_cashflow(crop$cashflow_economic_total,sc$crop_parcel_area_ha)
    crop$initial_cash_financing_gap_lcu_per_ha<-crop$initial_cash_financing_gap_lcu
  }
  farm_account$econ_long_farm<-e;farm_account$coffee_area_ha<-sc$area_ha
  farm_account$crop_parcel_area_ha<-if(is.null(crop)) 0 else sc$crop_parcel_area_ha
  farm_account$total_area_ha<-farm_account$coffee_area_ha+farm_account$crop_parcel_area_ha
  farm_account$initial_cash_financing_gap_lcu_per_farm<-farm_account$initial_cash_financing_gap_lcu
  nutrient<-fc_nutrients(e,cat)
  nutrient_by_enterprise<-nutrient %>% group_by(year,parcel_id,enterprise_id) %>% summarise(total_N_kg=sum(total_N_kg),effective_N_kg=sum(effective_N_kg),P2O5_kg=sum(P2O5_kg),K2O_kg=sum(K2O_kg),.groups="drop")
  # Existing labor accounting summaries (not household availability tests).
  labor_summary<-e %>% filter(input=="labor",quantity>0) %>% group_by(year,parcel_id,enterprise_id,module_id,production_cycle) %>% summarise(labor_days=sum(quantity),paid_labor_days=sum(quantity*ifelse(resource_use=="fam_hire",paid_share_proxy,cash_share_used)),family_labor_days=sum(quantity*ifelse(resource_use=="fam_hire",family_share_proxy,0)),.groups="drop")
  supply_summary<-data.frame(year=0:sc$horizon_years)
  for(v in c("requested_kg","on_farm_kg","purchased_kg")) supply_summary[[v]]<-vapply(supply_summary$year,function(y) sum(allocated$allocation[[v]][allocated$allocation$year==y]),numeric(1))
  supply_summary$capacity_kg<-vapply(supply_summary$year,function(y) fc_supply_cap(sc,rules,y),numeric(1))
  supply_summary$unused_capacity_kg<-pmax(0,supply_summary$capacity_kg-supply_summary$on_farm_kg)
  product_supply<-allocated$allocation %>% group_by(year,fertilizer_id) %>% summarise(requested_kg=sum(requested_kg),on_farm_kg=sum(on_farm_kg),purchased_kg=sum(purchased_kg),.groups="drop")
  sp<-book("Farm_organic_supply")
  product_supply$capacity_kg<-vapply(seq_len(nrow(product_supply)),function(i) {
    raw<-sp[fc_key(sp$fertilizer_id)==product_supply$fertilizer_id[i],paste0("quantity_y",product_supply$year[i]),drop=TRUE]
    if(length(raw)) fc_num(raw[1]) else NA_real_
  },numeric(1))
  out<-c(list(version="FinCaf 1.0.0",scenario=sc,workbook=normalizePath(path),currency=sc$currency,illustrative_demo=isTRUE(sc$illustrative_demo),farm_state=sc$farm_state,profile_metadata=meta,
    econ_long_farm=e,econ_long_baseline_profile=reference[reference$module_id=="profile",,drop=FALSE],baseline_component_stock=comps$stock,
    tree_accounting=tree$accounting,tree_stock_by_year=tree$annual,perennial_replacement_table=tree$replacement_table,tree_transition_rows=e[e$module_id%in%c("tree_management_removal","shade_tree_management_addition"),,drop=FALSE],
    density_factors=data.frame(base_coffee_density=base_density,target_coffee_density=target_density,coffee_quantity_scale=target_density/base_density,density_yield_multiplier=response$density_mult,mature_shade_management_scale=tree$accounting$shade_management_scale),
    organic_fertilizer_allocation=allocated$allocation,organic_fertilizer_supply=supply_summary,organic_supply_by_product=product_supply,fertilizer_labor_diagnostics=labor$diagnostics,fertilizer_scenario_rows=e[e$module_id=="fertilizer_scenario",,drop=FALSE],
    nutrient_accounting=nutrient,nutrient_by_enterprise=nutrient_by_enterprise,n_response_table=response$n_response_table,yield_scale_table=response$yield_scale_table,labor_by_enterprise=labour_safe(labor_summary),
    price_overrides_used=e[e$price_source_used%in%c("income_override","input_override"),,drop=FALSE],coffee_price_premium_pct_used=sc$coffee_price_premium_pct,crop_parcel=crop,milpa_parcel=crop,combined_farm=farm_account),coffee)
  out$initial_cash_financing_gap_lcu_per_ha<-coffee$initial_cash_financing_gap_lcu
  out$cashflow_cash_total_farm<-fc_scale_cashflow(coffee$cashflow_cash_total,sc$area_ha)
  out$cashflow_economic_total_farm<-fc_scale_cashflow(coffee$cashflow_economic_total,sc$area_ha)
  out$cashflow_by_system<-out$cashflow_cash_by_system;out$cashflow_total<-out$cashflow_cash_total
  out$npv<-out$finance_results$value[out$finance_results$perspective=="cash" & out$finance_results$indicator=="npv_net_cashflow"]
  out$validation<-fincaf_validate_results(out)
  if(any(!out$validation$pass)) stop("Internal invariant failed: ",paste(out$validation$test[!out$validation$pass],collapse=", "))
  out
}
# Kept as a data-frame coercion for stable output type.
labour_safe <- function(x) as.data.frame(x)

fincaf_input_check <- function(path,scenario=fincaf_scenario(),sheet_overrides=list()) read_clean_fincaf(path,scenario,sheet_overrides,check_only=TRUE)

# 10. Diagnostics, comparison and export --------------------------------------
fincaf_validate_results <- function(out,tolerance=1e-7) {
  e<-out$econ_long_farm; sc<-out$scenario; a<-out$organic_fertilizer_allocation; s<-out$organic_fertilizer_supply
  cf<-out$combined_farm$cashflow_cash_total; ec<-out$combined_farm$cashflow_economic_total
  near<-function(x,y) all(is.finite(x)&is.finite(y)&abs(x-y)<=tolerance*pmax(1,abs(x),abs(y)))
  fy<-out$combined_farm$finance_results
  fn<-function(p,k) fy$value[fy$perspective==p&fy$indicator==k]
  checks<-c(
    positive_rows_have_values=all(is.finite(e$unit_value[e$quantity>0])),
    cash_cost_not_above_economic=all(e$cash_cost_lcu<=e$economic_cost_lcu+tolerance),
    cash_income_not_above_economic=all(e$cash_income_lcu<=e$economic_income_lcu+tolerance),
    organic_mass_conserved=near(a$requested_kg,a$on_farm_kg+a$purchased_kg),
    explicit_purchase_preserved=all(a$on_farm_kg[a$requested_source=="purchase"]<=tolerance),
    single_farm_supply_cap=all(s$on_farm_kg[is.finite(s$capacity_kg)]<=s$capacity_kg[is.finite(s$capacity_kg)]+tolerance),
    product_supply_caps=all(out$organic_supply_by_product$on_farm_kg[is.finite(out$organic_supply_by_product$capacity_kg)]<=out$organic_supply_by_product$capacity_kg[is.finite(out$organic_supply_by_product$capacity_kg)]+tolerance),
    unlevered_npv_cash_identity=near(fn("cash","npv_project_unlevered"),fn("cash","npv_total_benefits")-fn("cash","npv_total_cost")),
    unlevered_npv_economic_identity=near(fn("economic","npv_project_unlevered"),fn("economic","npv_total_benefits")-fn("economic","npv_total_cost")),
    economic_account_has_no_debt=all(ec$loan_lcu==0&ec$debt_service_lcu==0),
    financial_years_complete=identical(as.integer(cf$year),0:sc$horizon_years),
    tree_stock_nonnegative=all(out$tree_stock_by_year$total_woody_shade_trees_ha>=-tolerance),
    whole_farm_cash_cost_identity=near(sum(cf$total_cost_lcu),sum(e$cash_cost_lcu)),
    whole_farm_income_identity=near(sum(cf$income_lcu),sum(e$cash_income_lcu)),
    loan_principal_balanced=if(sc$financing_mode=="transition_loan") near(sum(cf$loan_lcu),sum(cf$loan_principal_repayment_lcu)) else TRUE,
    n_response_off_invariant=if(!isTRUE(sc$enable_n_yield_response)) near(out$n_response_table$n_yield_mult,1) else TRUE,
    density_response_off_invariant=if(!isTRUE(sc$enable_density_yield_response)) near(out$density_factors$density_yield_multiplier,1) else TRUE)
  data.frame(test=names(checks),pass=as.logical(checks),row.names=NULL)
}
validate_baseline_invariance <- function(out,tolerance=1e-9) {
  sc<-out$scenario;df<-out$density_factors;nt<-out$n_response_table
  same_n<-if(any(!is.finite(nt$n_eff_base)|!is.finite(nt$n_eff_scen))) NA else all(abs(nt$n_eff_base-nt$n_eff_scen)<tolerance)
  same_density<-abs(df$base_coffee_density-df$target_coffee_density)<tolerance
  expected<-c(same_density,!isTRUE(sc$enable_density_yield_response)||same_density,if(!isTRUE(sc$enable_n_yield_response)) TRUE else same_n)
  observed<-c(abs(df$coffee_quantity_scale-1)<tolerance,abs(df$density_yield_multiplier-1)<tolerance,all(abs(nt$n_yield_mult-1)<tolerance))
  data.frame(test=c("coffee_density_unchanged","density_yield_multiplier_is_1","n_yield_multiplier_is_1"),pass=observed,expected_invariant=expected,status=ifelse(is.na(expected),"insufficient_data",ifelse(expected&observed,"expected_invariance",ifelse(expected&!observed,"unexpected_change",ifelse(observed,"unchanged_in_scenario","scenario_change")))))
}
fincaf_diagnostics <- function(out,income_rows=20) {
  cat("\n=============== ",out$version," ===============\n",sep="")
  if(isTRUE(out$illustrative_demo)) cat("ILLUSTRATIVE TEST VALUATIONS ONLY - not actual farm profitability.\n")
  cat("Profile:",out$scenario$profile_id," | State:",out$farm_state," | Currency:",out$currency,"\n")
  cat("\nCoffee-side financial indicators (per coffee ha):\n");print(out$finance_results,row.names=FALSE)
  if(!is.null(out$crop_parcel)) {cat("\nIndependent crop parcel (per crop ha, no separate debt):\n");print(out$crop_parcel$finance_results,row.names=FALSE)}
  cat("\nCombined farm financial indicators (whole farm; financing once):\n");print(out$combined_farm$finance_results,row.names=FALSE)
  cat("\nWhole-farm early unlevered cash financing gap:",round(out$combined_farm$initial_cash_financing_gap_lcu_per_farm,2),out$currency,"\n")
  cat("\nTree accounting (stems/coffee ha):\n");print(out$tree_accounting,row.names=FALSE)
  cat("\nOrganic fertilizer allocation (kg/farm/year):\n");print(out$organic_fertilizer_supply,row.names=FALSE)
  cat("\nIncome diagnostics (whole farm):\n");print(utils::head(out$combined_farm$income_diagnostics,if(is.infinite(income_rows)) nrow(out$combined_farm$income_diagnostics) else income_rows),row.names=FALSE)
  cat("\nFinance diagnostics (whole farm):\n");print(out$combined_farm$finance_diagnostics[,c("perspective","series","irr_status","payback_status","payback_year")],row.names=FALSE)
  cat("\nInvariant checks:\n");print(out$validation,row.names=FALSE)
  invisible(out)
}
fincaf_compare_transition <- function(baseline,action,early_years=NULL) {
  a<-baseline$scenario;b<-action$scenario
  if(a$currency!=b$currency||a$horizon_years!=b$horizon_years||abs(a$discount_rate-b$discount_rate)>1e-12) stop("Compare scenarios only with matching currency, horizon and discount rate.")
  if(!identical(isTRUE(a$illustrative_demo),isTRUE(b$illustrative_demo))) stop("Do not compare illustrative test valuations against a real financial scenario.")
  early_years<-early_years%||%a$loan_basis_years
  if(any(!early_years%in%0:a$horizon_years)) stop("early_years outside model horizon.")
  A<-baseline$combined_farm;B<-action$combined_farm
  indicators<-merge(A$finance_results,B$finance_results,by=c("perspective","indicator","unit","currency"),suffixes=c("_baseline","_action"),sort=FALSE)
  indicators$increment<-indicators$value_action-indicators$value_baseline
  annual<-bind_rows(lapply(c("cash","economic"),function(p) {
    x<-A[[paste0("cashflow_",p,"_total")]];y<-B[[paste0("cashflow_",p,"_total")]]
    data.frame(perspective=p,year=x$year,baseline_project_net_lcu=x$income_lcu-x$total_cost_lcu,action_project_net_lcu=y$income_lcu-y$total_cost_lcu,incremental_cost_lcu=y$total_cost_lcu-x$total_cost_lcu,incremental_benefit_lcu=y$income_lcu-x$income_lcu,incremental_project_net_lcu=(y$income_lcu-y$total_cost_lcu)-(x$income_lcu-x$total_cost_lcu),incremental_reported_cashflow_lcu=y$net_cashflow_lcu-x$net_cashflow_lcu)
  }))
  early<-annual %>% filter(year%in%early_years) %>% group_by(perspective) %>% summarise(incremental_gross_cost_lcu=sum(incremental_cost_lcu),incremental_benefit_lcu=sum(incremental_benefit_lcu),incremental_net_project_lcu=sum(incremental_project_net_lcu),.groups="drop")
  list(currency=a$currency,illustrative_demo=isTRUE(a$illustrative_demo),areas=data.frame(scenario=c("baseline","action"),coffee_area_ha=c(A$coffee_area_ha,B$coffee_area_ha),crop_parcel_area_ha=c(A$crop_parcel_area_ha,B$crop_parcel_area_ha),total_area_ha=c(A$total_area_ha,B$total_area_ha)),finance_comparison=indicators,annual_incremental=annual,early_transition=early,initial_cash_gap_lcu=c(baseline=A$initial_cash_financing_gap_lcu_per_farm,action=B$initial_cash_financing_gap_lcu_per_farm))
}
fincaf_export <- function(out,directory="FinCaf_output") {
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  write<-function(x,name) if(is.data.frame(x)) utils::write.csv(x,file.path(directory,paste0(name,".csv")),row.names=FALSE,na="")
  for(n in c("econ_long","econ_long_farm","finance_results","finance_diagnostics","income_diagnostics","cashflow_cash_total","cashflow_economic_total","n_response_table","yield_scale_table","organic_fertilizer_allocation","organic_fertilizer_supply","organic_supply_by_product","fertilizer_labor_diagnostics","nutrient_accounting","nutrient_by_enterprise","labor_by_enterprise","tree_accounting","tree_stock_by_year","baseline_component_stock","perennial_replacement_table","transition_cost_components","validation")) write(out[[n]],n)
  for(n in c("finance_results","finance_diagnostics","cashflow_cash_total","cashflow_economic_total","transition_cost_components","income_diagnostics","finance_cashflow_diagnostics")) write(out$combined_farm[[n]],paste0("combined_farm_",n))
  if(!is.null(out$crop_parcel)) for(n in c("finance_results","finance_diagnostics","cashflow_cash_per_ha","cashflow_economic_per_ha","income_diagnostics")) write(out$crop_parcel[[n]],paste0("crop_parcel_",n))
  saveRDS(out,file.path(directory,"FinCaf_result.rds"))
  writeLines(c(out$version,paste("Currency:",out$currency),paste("Illustrative test valuations:",out$illustrative_demo),"econ_long.csv: per coffee ha, including farm-level apiary normalized by coffee area.","econ_long_farm.csv: whole-farm absolute annual activity amounts.","combined_farm_*: whole farm; financing applied once.","crop_parcel_*: independent crop parcel per ha, unlevered.","No empirical validation is implied by these outputs."),file.path(directory,"READ_ME.txt"))
  invisible(directory)
}
