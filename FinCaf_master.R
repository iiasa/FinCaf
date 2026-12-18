# ============================================================================
# FinCaf | Financing Coffee in Agroforestry
# Configure sections 1-9, then source the complete script.
# Open the FinCaf folder as the working directory. See the model documentation.
# ============================================================================

# 1. Getting started and paths -----------------------------------------------
# Install once if needed: install.packages(c("readxl", "dplyr", "tidyr"))
project_dir <- "."
application <- "Mexico"              # Mexico | international
output_folder <- file.path(project_dir, "FinCaf_output")

# 2. Run configuration -------------------------------------------------------
run_mode <- if (application == "Mexico") "run" else "input_check"
# input_check: identify missing inputs; run: calculate financial results.
export_results <- TRUE
run_action_comparison <- FALSE      # TRUE activates section 9
# Exports overwrite files of the same name; older unrelated files may remain.

# 3. Farm characterization ---------------------------------------------------
farm <- list(
  # RUSTIC | TRAD_POLY | COM_POLY | SHADED_MONO | SUN_MONO | OWN_FARM
  profile_id = "TRAD_POLY",
  farm_state = "existing",          # existing | renovation | new_establishment
  currency = if (application == "Mexico") "MXN" else "MXN", # enter local ISO code
  country = if (application == "Mexico") "Mexico" else NULL,
  region = if (application == "Mexico") "Oaxaca" else NULL,
  area_ha = 1,                      # coffee area only
  include_technical_assistance = FALSE
)

# 4. Farm composition --------------------------------------------------------
composition <- list(
  # Existing stocks: mature trees and companion plants per coffee hectare.
  existing_tree_density_override = NULL,
  baseline_component_overrides = NULL, # e.g. c(cacao = 0, banana = 20)
  component_reference_modules = NULL,  # e.g. c(my_crop = "own_eba_01")
  retain_existing_woody_on_new = FALSE,
  retain_existing_components_on_new = FALSE,

  # Additional enterprises and independent crop parcel.
  include_milpa = FALSE,             # integrated MILPA: new establishment only
  include_apiculture = FALSE,
  apiculture_hives = 10,
  crop_parcel_profile = "none",      # none | highland | lowland | own_parcel
  crop_parcel_area_ha = 1            # additional area, outside coffee hectares
)

# 5. Ecosystem-based adaptation practices ------------------------------------
eba <- list(
  # cacao | banana | cardamom | woody_shade_trees | meliferous_species |
  # lemon_persa | peach; see EBA_module_metadata.
  include_perennials = character(0),       # e.g. c("banana", "woody_shade_trees")
  include_cover_crops = character(0),      # e.g. "arachis"
  include_soil_conservation = character(0), # e.g. "terraces", "living_barriers"
  include_own_ebas = character(0),         # e.g. "own_eba_01"
  eba_module_scales = NULL,                # e.g. c(banana = 0.5)
  enforce_organic_compatibility = FALSE
)

# 6. Management options ------------------------------------------------------
management <- list(
  # Woody shade management and replacement of productive perennials.
  shade_tree_management_target = NULL,
  perennial_replacement_share = NULL,     # e.g. c(cacao = 0.25)
  tree_felling_handling_days_per_tree = NULL,
  removed_tree_salvage_value_lcu_per_tree = 0,
  coffee_removal_days_per_plant = NULL,
  harvest_firewood = FALSE,
  firewood_harvest_year = NULL,
  firewood_harvest_share = NULL,
  firewood_kg_per_tree = NULL,

  # Coffee density and optional yield response.
  coffee_density_target = NULL,
  enable_density_yield_response = FALSE,
  coffee_density_yield_max_change = 0.10,
  coffee_density_response_min = NULL,
  coffee_density_response_max = NULL,

  # Coffee fertilizer program; other enterprises retain their schedules.
  enable_fertilizer_module = FALSE,
  # baseline | organic_only | mineral_blended | mineral_dap_only | mixed_topup
  fert_strategy = "baseline",
  fert_program_start_year = 4,
  fert_target_N_kg_ha = NULL,
  fert_target_P2O5_kg_ha = 0,
  fert_target_K2O_kg_ha = 0,
  organic_total_kg_ha = NULL,
  organic_recipe = NULL,                 # e.g. c(compost = 1)
  organic_on_farm_available_kg_farm = NULL, # whole-farm annual supply
  organic_source_by_product = NULL,       # e.g. c(compost = "on_farm")
  fertilizer_quantity_multipliers = NULL, # baseline program only
  n_fixation_overrides = NULL,
  mineral_application_days_per_kg = NULL,

  # Optional nitrogen response; no calibrated full-sun response class.
  enable_n_yield_response = FALSE,
  n_response_class_override = NULL,
  n_yield_mult_min = 0.5,
  n_yield_mult_max = 3.0,

  # Labor intensity.
  labor_intensity = "baseline",          # baseline | low | mid | high
  labor_intensity_step = 0.20
)

# 7. Economic parameters ------------------------------------------------------
economics <- list(
  # Use one local currency for all prices and wages. No currency conversion.
  use_labor_context_wage = TRUE,
  labor_context_id = if (application == "Mexico") "MX_OAXACA" else "LOCAL",
  price_context_id = if (application == "Mexico") "MX_OAXACA" else "LOCAL",
  crop_parcel_labor_context_id = NULL,
  crop_parcel_price_context_id = NULL,
  fertilizer_price_source = "local_context", # local_context | parameters | catalogue

  # Selling prices, input costs and share sold. NULL uses workbook values.
  marketed_share_overrides = NULL,           # e.g. c(cacao = 0.8)
  crop_parcel_marketed_share_overrides = NULL,
  price_override_named = NULL,               # e.g. c(cafe_arabica = 70)
  input_price_override_named = NULL,         # e.g. c("compost::LCU/kg" = 1.71)
  coffee_price_premium_pct = 0,              # fraction: 0.15 = 15% coffee premium

  # Land: none | rent | opportunity | purchase.
  coffee_land_mode = "none",
  coffee_land_price_lcu_ha = 0,
  crop_parcel_land_mode = "none",
  crop_parcel_land_price_lcu_ha = 0,
  land_purchase_terminal_value_fraction = 1
)

# 8. Investment and financing ------------------------------------------------
finance <- list(
  horizon_years = 20,                 # 1-20 years
  discount_rate = 0.10,
  financing_mode = "none",           # none | implicit_balance | transition_loan
  interest_rate_finance = 0.03,
  loan_horizon_years = 15,
  loan_start_year = 3,
  loan_basis_years = 0:2
)

# 9. Alternative scenario ---------------------------------------------------
# Change only the selected baseline settings; all others are inherited.
# For a transition comparison, set run_action_comparison = TRUE in section 2.
action_changes <- list(
  include_perennials = c("banana", "woody_shade_trees"),
  eba_module_scales = c(banana = 1, woody_shade_trees = 1),
  include_cover_crops = "arachis",
  include_apiculture = TRUE,
  apiculture_hives = 10
)

# 10. Model execution and exports (no edits needed) ---------------------------
stopifnot(application %in% c("Mexico", "international"),
          run_mode %in% c("input_check", "run"),
          is.logical(export_results), length(export_results) == 1L, !is.na(export_results),
          is.logical(run_action_comparison), length(run_action_comparison) == 1L,
          !is.na(run_action_comparison))

path_model <- file.path(project_dir, "FinCaf.R")
path_parameters <- file.path(project_dir, switch(application,
  Mexico = "FinCaf_Parameters_Mexico.xlsx",
  international = "FinCaf_Parameters.xlsx"
))
if (!file.exists(path_model) || !file.exists(path_parameters)) {
  stop("Open the FinCaf folder as the working directory or adjust project_dir in section 1.")
}
if (!is.character(farm$currency) || length(farm$currency) != 1L ||
    is.na(farm$currency) || !grepl("^[A-Za-z]{3}$", farm$currency)) {
  stop("Enter a three-letter local currency code in section 3.")
}
source(path_model)

baseline_args <- c(farm, composition, eba, management, economics, finance)
if (anyDuplicated(names(baseline_args))) stop("Duplicate baseline setting.")
sc_baseline <- do.call(fincaf_scenario, c(baseline_args, list(illustrative_demo = FALSE)))
sc_action <- NULL
out_baseline <- out_action <- transition <- NULL
requirements <- action_requirements <- NULL

if (run_action_comparison) {
  if (!is.list(action_changes) || anyDuplicated(names(action_changes)) ||
      (length(action_changes) && (is.null(names(action_changes)) ||
       any(!names(action_changes) %in% names(baseline_args))))) {
    stop("Use unique baseline setting names in action_changes (section 9).")
  }
  action_args <- baseline_args
  action_args[names(action_changes)] <- action_changes
  sc_action <- do.call(fincaf_scenario, c(action_args, list(illustrative_demo = FALSE)))
  if (sc_baseline$currency != sc_action$currency ||
      sc_baseline$horizon_years != sc_action$horizon_years ||
      abs(sc_baseline$discount_rate - sc_action$discount_rate) > 1e-12) {
    stop("Baseline and action must use the same currency, horizon and discount rate.")
  }
}

if (run_mode == "input_check") {
  requirements <- fincaf_input_check(path_parameters, sc_baseline)
  cat("\nBaseline: active local input requirements (no finance calculated):\n")
  print(as.data.frame(requirements$issues), row.names = FALSE)
  if (export_results) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(requirements$issues, file.path(output_folder, "local_inputs_required.csv"), row.names = FALSE, na = "")
    utils::write.csv(requirements$activity_requirements, file.path(output_folder, "active_activity_inputs.csv"), row.names = FALSE, na = "")
  }
  if (run_action_comparison) {
    action_requirements <- fincaf_input_check(path_parameters, sc_action)
    cat("\nAction: active local input requirements (no finance calculated):\n")
    print(as.data.frame(action_requirements$issues), row.names = FALSE)
    if (export_results) {
      utils::write.csv(action_requirements$issues, file.path(output_folder, "action_local_inputs_required.csv"), row.names = FALSE, na = "")
      utils::write.csv(action_requirements$activity_requirements, file.path(output_folder, "action_active_activity_inputs.csv"), row.names = FALSE, na = "")
    }
  }
  if (nrow(requirements$issues) == 0L &&
      (!run_action_comparison || nrow(action_requirements$issues) == 0L)) {
    message("No missing active inputs detected. Set run_mode = 'run' to calculate finance.")
  }
} else {
  out_baseline <- read_clean_fincaf(path_parameters, sc_baseline)
  fincaf_diagnostics(out_baseline)
  print(validate_baseline_invariance(out_baseline), row.names = FALSE)
  if (export_results) fincaf_export(out_baseline, file.path(output_folder, "baseline"))

  if (run_action_comparison) {
    out_action <- read_clean_fincaf(path_parameters, sc_action)
    fincaf_diagnostics(out_action)
    transition <- fincaf_compare_transition(out_baseline, out_action)
    print(transition$finance_comparison, row.names = FALSE)
    if (export_results) {
      fincaf_export(out_action, file.path(output_folder, "action"))
      utils::write.csv(transition$finance_comparison, file.path(output_folder, "transition_comparison.csv"), row.names = FALSE, na = "")
      utils::write.csv(transition$annual_incremental, file.path(output_folder, "transition_annual.csv"), row.names = FALSE, na = "")
      utils::write.csv(transition$early_transition, file.path(output_folder, "transition_early_years.csv"), row.names = FALSE, na = "")
    }
  }
}

# Main results: out_baseline$combined_farm$finance_results (whole farm),
# out_baseline$econ_long_farm (annual activities), transition (if enabled).
# Labor totals are requirements, not household capacity constraints.
