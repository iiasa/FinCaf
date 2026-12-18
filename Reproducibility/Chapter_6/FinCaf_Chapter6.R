# FinCaf | Chapter 6: Mexican reference application and sensitivity analysis
# Run from the FinCaf repository root:
# source("Reproducibility/Chapter_6/FinCaf_Chapter6.R")
# Uses the published Mexican reference workbook, not the master configuration.

path_model <- "FinCaf.R"
path_mx <- "FinCaf_Parameters_Mexico.xlsx"
benchmark_folder <- file.path("FinCaf_output", "Reproducibility", "Chapter_6")
stopifnot(file.exists(path_model), file.exists(path_mx))
source(path_model)
dir.create(benchmark_folder, recursive = TRUE, showWarnings = FALSE)

# Select the documented sensitivity analyses.
run_land_sensitivity <- TRUE
run_labor_sensitivity <- TRUE
run_fertilizer_sensitivity <- TRUE
profiles <- c("RUSTIC", "TRAD_POLY", "COM_POLY", "SHADED_MONO", "SUN_MONO")

# Fixed comparison boundary, regardless of earlier master edits.
make_sc <- function(p) fincaf_scenario(
  profile_id = p, farm_state = "existing", currency = "MXN",
  country = "Mexico", region = "Oaxaca", area_ha = 1,
  horizon_years = 20, discount_rate = 0.10,
  labor_context_id = "MX_OAXACA", price_context_id = "MX_OAXACA",
  financing_mode = "none", coffee_land_mode = "none",
  illustrative_demo = FALSE
)

# Every run validates active inputs and results.
run_mx <- function(path, sc) {
  out <- read_clean_fincaf(path, scenario = sc)
  stopifnot(all(out$validation$pass))
  out
}
run_profiles <- function(path) setNames(lapply(profiles, function(p) {
  message("Running ", basename(path), " / ", p)
  run_mx(path, make_sc(p))
}), profiles)

# Compact year-5 reports. Land is a separate enterprise in FinCaf.
cat_mx <- readxl::read_excel(path_mx, sheet = "Fertilizer_catalogue")
organic_ids <- cat_mx$fertilizer_id[grepl("^organic", cat_mx$category)]
metric <- function(out, perspective) {
  f <- out$combined_farm$finance_results
  f$value[f$perspective == perspective & f$indicator == "npv_net_cashflow"]
}
annual <- function(out, case_name) {
  e <- out$econ_long_farm %>% filter(year == 5)
  c <- e %>% filter(enterprise_id == "coffee", parcel_id == "coffee_parcel")
  y <- sum(c$quantity[c$type == "income" & c$product == "cafe_arabica"])
  f <- c %>% filter(input == "fertilizer", type != "income", quantity > 0)
  l <- e %>% filter(enterprise_id == "land", parcel_id == "coffee_parcel")
  post <- c %>% filter(input == "labor", production_cycle == "post_harvest")
  labor <- c %>% filter(input == "labor")
  eco <- sum(c$economic_cost_lcu)
  cash <- sum(c$cash_cost_lcu)
  land <- sum(l$economic_cost_lcu)
  data.frame(
    profile_id = out$scenario$profile_id, case = case_name,
    yield_kg = y, labor_days = sum(labor$quantity),
    hired_labor_cost = sum(labor$cash_cost_lcu),
    economic_labor_cost = sum(labor$economic_cost_lcu),
    organic_kg = sum(f$quantity[f$fertilizer_id %in% organic_ids]),
    mineral_kg = sum(f$quantity[!f$fertilizer_id %in% organic_ids]),
    effective_N_kg = out$n_response_table$n_eff_scen[out$n_response_table$year == 5],
    n_yield_multiplier = out$n_response_table$n_yield_mult[out$n_response_table$year == 5],
    fertilizer_cash_cost = sum(f$cash_cost_lcu),
    fertilizer_economic_cost = sum(f$economic_cost_lcu),
    depreciation = sum(c$economic_cost_lcu[c$input == "equipment_depreciation"]),
    renovation_allowance = sum(c$economic_cost_lcu[c$input == "plantation_renovation"]),
    misc_cost = sum(c$economic_cost_lcu[c$input == "misc"]),
    land_opportunity = land,
    coffee_cash_cost = cash, coffee_economic_cost = eco,
    coffee_cash_cost_per_kg = cash / y,
    coffee_economic_cost_per_kg = eco / y,
    coffee_plus_land_cost_per_kg = (eco + land) / y,
    coffee_net_cash = sum(c$cash_income_lcu) - cash,
    coffee_net_economic = sum(c$economic_income_lcu) - eco,
    coffee_plus_land_net_economic = sum(c$economic_income_lcu) - eco - land,
    # Approximate ICO comparable boundary: includes depreciation but excludes
    # separate post-harvest labor and plantation amortization. No land/transport.
    ico_core_cost_proxy_per_kg = (eco - sum(post$economic_cost_lcu) -
      sum(c$economic_cost_lcu[c$input == "plantation_renovation"])) / y,
    farm_net_cash = sum(e$cash_income_lcu - e$cash_cost_lcu),
    farm_net_economic = sum(e$economic_income_lcu - e$economic_cost_lcu),
    farm_cash_npv = metric(out, "cash"), farm_economic_npv = metric(out, "economic")
  )
}

# 1. Five reference farms; mature-year and discounted accounts.
out_mexico <- run_profiles(path_mx)
mx_reference <- bind_rows(lapply(out_mexico, annual, case_name = "reference"))
write.csv(mx_reference, file.path(benchmark_folder, "reference_profiles.csv"), row.names = FALSE)
print(as.data.frame(mx_reference), row.names = FALSE)

# ICO/COSA (2025), Mexico's Coffee Value Chain, Table 4.1.3, p. 28.
# Use reported group mean cost/qq, not the ratio of mean cost and mean yield.
# One dry-parchment quintal = 57.5 kg (the documented comparison convention).
ico <- data.frame(
  profile_id = profiles,
  ico_quintile = c("II", "III", "IV", "V", "V"),
  ico_mean_yield_qq_ha = c(5.73, 8.90, 13.61, 25.99, 25.99),
  ico_comparable_cost_MXN_qq = c(2326, 2032, 1715, 1528, 1528),
  ico_comparable_cost_MXN_ha = c(13231, 18079, 23338, 37906, 37906)
) %>% mutate(
  ico_mean_yield_kg_ha = ico_mean_yield_qq_ha * 57.5,
  ico_comparable_cost_MXN_kg = ico_comparable_cost_MXN_qq / 57.5
)
ico_benchmark <- mx_reference %>%
  select(profile_id, yield_kg, coffee_economic_cost_per_kg, ico_core_cost_proxy_per_kg) %>%
  left_join(ico, by = "profile_id") %>%
  mutate(deviation_pct = 100 * (ico_core_cost_proxy_per_kg / ico_comparable_cost_MXN_kg - 1))
write.csv(ico_benchmark, file.path(benchmark_folder, "ico_benchmark.csv"), row.names = FALSE)

# Detailed year-5 cost and enterprise composition for the reference farms.
mexico_year5 <- bind_rows(lapply(profiles, function(p) {
  out_mexico[[p]]$econ_long_farm %>% filter(year == 5) %>% mutate(profile_id = p)
}))
coffee_cost_breakdown <- mexico_year5 %>%
  filter(enterprise_id == "coffee", type != "income") %>%
  group_by(profile_id, input) %>%
  summarise(cash_cost = sum(cash_cost_lcu), economic_cost = sum(economic_cost_lcu), .groups = "drop") %>%
  filter(cash_cost > 0 | economic_cost > 0) %>%
  arrange(match(profile_id, profiles), input)
enterprise_benchmark <- mexico_year5 %>%
  mutate(enterprise_group = case_when(
    enterprise_id == "coffee" ~ "Coffee",
    enterprise_id %in% c("cacao", "banana") ~ "Companion crops",
    TRUE ~ "Other / shared farm activities"
  )) %>%
  group_by(profile_id, enterprise_group) %>%
  summarise(labor_days = sum(quantity[input == "labor"]),
    cash_cost = sum(cash_cost_lcu), economic_cost = sum(economic_cost_lcu),
    cash_income = sum(cash_income_lcu), economic_income = sum(economic_income_lcu),
    .groups = "drop") %>%
  mutate(net_cash_income = cash_income - cash_cost,
         net_economic_income = economic_income - economic_cost) %>%
  arrange(match(profile_id, profiles))
write.csv(coffee_cost_breakdown, file.path(benchmark_folder, "coffee_cost_breakdown.csv"), row.names = FALSE)
write.csv(enterprise_benchmark, file.path(benchmark_folder, "enterprise_benchmark.csv"), row.names = FALSE)

# 2. Optional land: only the economic account changes; no rent or purchase.
if (run_land_sensitivity) {
  mx_land <- bind_rows(lapply(profiles, function(p) {
    sc <- make_sc(p)
    sc$coffee_land_mode <- "opportunity"
    sc$coffee_land_price_lcu_ha <- 4020
    annual(run_mx(path_mx, sc), "land_opportunity")
  }))
  write.csv(bind_rows(mx_reference, mx_land), file.path(benchmark_folder, "land_sensitivity.csv"), row.names = FALSE)
}

# 3. Optional paid labor: only the share changes, not wage or physical labor.
# Uses productivity-group shares as proxies across the full labor boundary.
if (run_labor_sensitivity) {
  context <- setNames(c("MX_OAXACA_QII", "MX_OAXACA_QIII", "MX_OAXACA_QIV",
                        "MX_OAXACA_QV", "MX_OAXACA_QV"), profiles)
  mx_labor <- bind_rows(lapply(profiles, function(p) {
    sc <- make_sc(p)
    sc$labor_context_id <- context[[p]]
    annual(run_mx(path_mx, sc), "ICO_hired_share")
  }))
  write.csv(bind_rows(mx_reference, mx_labor), file.path(benchmark_folder, "labor_sensitivity.csv"), row.names = FALSE)
}

# 4. Fertilizer alternatives for SHADED_MONO only; no new response function.
# Scales maintenance quantities, not establishment inputs. These are exploratory
# interventions, NOT fertilizer recommendations. Mineral-only = remove compost;
# lower mixed = half compost, 75% of each mineral dose. Preserve actual sourcing.
# Compare same intervention with N response off/on; full sun has no calibrated
# response class, so do not transfer the low-shade response to SUN_MONO.
if (run_fertilizer_sensitivity) {
  programs <- list(reference = numeric(0), mineral_only = c(compost = 0),
    reduced_mixed = c(compost = 0.5, npk_18_12_06 = 0.75,
                      urea_46_0_0 = 0.75, kcl_0_0_60 = 0.75))
  mx_fert <- bind_rows(lapply(names(programs), function(program) {
    bind_rows(lapply(c(FALSE, TRUE), function(n_on) {
      sc <- make_sc("SHADED_MONO")
      sc$fertilizer_quantity_multipliers <- programs[[program]]
      sc$enable_n_yield_response <- n_on
      o <- if (program == "reference" && !n_on) out_mexico$SHADED_MONO else run_mx(path_mx, sc)
      annual(o, paste0(program, if (n_on) "_N_on" else "_N_off"))
    }))
  }))
  write.csv(mx_fert, file.path(benchmark_folder, "fertilizer_sensitivity_shaded.csv"), row.names = FALSE)
  print(as.data.frame(mx_fert %>% select(case, organic_kg, mineral_kg, effective_N_kg,
    yield_kg, labor_days, fertilizer_cash_cost, coffee_cash_cost_per_kg,
    coffee_economic_cost_per_kg, coffee_net_cash, coffee_net_economic)), row.names = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path(benchmark_folder, "R_session_info.txt"))
message("Results saved in: ", benchmark_folder)
# For a future explicit renovation / new-establishment lifecycle analysis with
# this workbook, disable the annual proxies if already captured as investments:
# sc$input_price_override_named <- c("equipment_depreciation::LCU/ha" = 0,
#                                   "plantation_renovation::LCU/ha" = 0)
# Keep a separate actual asset/renovation investment schedule where appropriate.
