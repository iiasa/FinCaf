# FinCaf | Chapter 7.3: combined-management functional verification
# Run from the FinCaf repository root:
# source("Reproducibility/Chapter_7/FinCaf_Combined_management.R")
# Artificial valuations in the international workbook, not Mexican profitability.
# Reconstructs the documented A/B/C configurations; the original sc_action
# object was not saved in the handoff. Compare the results with Chapter 7.

path_model <- "FinCaf.R"
path_parameters <- "FinCaf_Parameters.xlsx"
out_dir <- file.path("FinCaf_output", "Reproducibility", "Chapter_7", "Combined_management")
stopifnot(file.exists(path_model), file.exists(path_parameters))
source(path_model)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# A: existing traditional polyculture + banana, woody shade and highland MILPA.
# No optional cover crop or apiary assumed in this documented reconstruction.
sc_A <- fincaf_scenario(
  profile_id = "TRAD_POLY", farm_state = "existing", currency = "MXN",
  area_ha = 1, horizon_years = 20, discount_rate = 0.10,
  include_perennials = c("banana", "woody_shade_trees"),
  include_cover_crops = character(0), include_apiculture = FALSE,
  crop_parcel_profile = "highland", crop_parcel_area_ha = 0.5,
  organic_on_farm_available_kg_farm = 1000,
  enable_fertilizer_module = FALSE, fert_strategy = "baseline",
  enable_n_yield_response = FALSE, financing_mode = "none",
  coffee_land_mode = "none", illustrative_demo = TRUE
)

# B: replacement coffee fertilizer program.
sc_B <- sc_A
sc_B$enable_fertilizer_module <- TRUE
sc_B$fert_strategy <- "organic_only"
sc_B$fert_program_start_year <- 4
sc_B$organic_total_kg_ha <- 1500
sc_B$organic_recipe <- c(compost = 1)
sc_B$organic_source_by_product <- c(compost = "on_farm")

# C: replacement program with nitrogen response enabled.
sc_C <- sc_B
sc_C$enable_n_yield_response <- TRUE

scenarios <- list(A = sc_A, B = sc_B, C = sc_C)
results <- lapply(scenarios, function(sc) {
  z <- read_clean_fincaf(path_parameters, sc)
  stopifnot(all(z$validation$pass))
  z
})

summary <- bind_rows(lapply(names(results), function(s) {
  z <- results[[s]]
  e <- z$econ_long_farm %>% filter(year == 5, enterprise_id == "coffee", parcel_id == "coffee_parcel")
  n <- z$n_response_table %>% filter(year == 5)
  f <- z$combined_farm$finance_results
  npv <- function(p) f$value[f$perspective == p & f$indicator == "npv_net_cashflow"]
  data.frame(scenario = s, effective_N_kg_ha = n$n_eff_scen,
    yield_kg_ha = sum(e$quantity[e$type == "income" & e$product == "cafe_arabica"]),
    n_yield_multiplier = n$n_yield_mult,
    coffee_labor_days = sum(e$quantity[e$input == "labor"]),
    yield_linked_coffee_labor_days = sum(e$quantity[e$input == "labor" & e$module_id == "profile" & e$scaling_driver == "yield"]),
    farm_cash_npv = npv("cash"), farm_economic_npv = npv("economic"))
})) %>% mutate(
  yield_linked_labor_difference_vs_B = yield_linked_coffee_labor_days - yield_linked_coffee_labor_days[scenario == "B"]
)
write.csv(summary, file.path(out_dir, "combined_management_summary.csv"), row.names = FALSE)
print(as.data.frame(summary), row.names = FALSE)

allocation <- results$C$organic_fertilizer_allocation %>%
  filter(year %in% 3:6) %>% group_by(year, parcel_id, enterprise_id, fertilizer_id) %>%
  summarise(demand_kg = sum(requested_kg), internal_kg = sum(on_farm_kg),
            purchased_kg = sum(purchased_kg), .groups = "drop")
write.csv(allocation, file.path(out_dir, "organic_allocation_C.csv"), row.names = FALSE)
write.csv(results$C$n_response_table, file.path(out_dir, "nitrogen_response_C.csv"), row.names = FALSE)

comparison_AB <- fincaf_compare_transition(results$A, results$B)
comparison_BC <- fincaf_compare_transition(results$B, results$C)
write.csv(comparison_AB$finance_comparison, file.path(out_dir, "finance_A_B.csv"), row.names = FALSE)
write.csv(comparison_BC$finance_comparison, file.path(out_dir, "finance_B_C.csv"), row.names = FALSE)

# Compare against the documented rounded checkpoint, not a new calibration.
checkpoint <- data.frame(scenario = c("A", "B", "C"),
  reported_effective_N = c(3.03, 5.625, 5.625),
  reported_yield = c(517.5, 517.5, 529.74),
  reported_multiplier = c(1, 1, 1.023656),
  reported_yield_linked_labor_difference = c(0, 0, 1.73),
  reported_cash_npv = c(48919.63, 45334.97, 45552.39),
  reported_economic_npv = c(56741.13, 52258.33, 51955.37))
checkpoint_check <- left_join(summary, checkpoint, by = "scenario") %>%
  mutate(effective_N_difference = effective_N_kg_ha - reported_effective_N,
         yield_difference = yield_kg_ha - reported_yield,
         multiplier_difference = n_yield_multiplier - reported_multiplier,
         yield_linked_labor_difference = yield_linked_labor_difference_vs_B - reported_yield_linked_labor_difference,
         cash_npv_difference = farm_cash_npv - reported_cash_npv,
         economic_npv_difference = farm_economic_npv - reported_economic_npv,
         matches_reported_rounding = abs(effective_N_difference) <= 0.0005 &
           abs(yield_difference) <= 0.0051 & abs(multiplier_difference) <= 0.00000051 &
           abs(yield_linked_labor_difference) <= 0.0051 &
           abs(cash_npv_difference) <= 0.0051 & abs(economic_npv_difference) <= 0.0051)
write.csv(checkpoint_check, file.path(out_dir, "documented_checkpoint_comparison.csv"), row.names = FALSE)
if (!all(checkpoint_check$matches_reported_rounding)) {
  warning("Review differences from the documented illustrative checkpoint; original scenario object unavailable.")
} else {
  message("All reconstructed scenarios match the rounded documented checkpoint.")
}
writeLines(capture.output(sessionInfo()), file.path(out_dir, "R_session_info.txt"))
message("Results saved in: ", out_dir)
