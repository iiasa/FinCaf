# FinCaf | Chapter 7: partial empirical checks and reported-budget replay
# Run from the FinCaf repository root:
# source("Reproducibility/Chapter_7/FinCaf_Validation_Evidence_checks.R")
# These diagnostics are not a complete farm simulation or NPV validation.

path_evidence <- file.path("Reproducibility", "Chapter_7", "FinCaf_Validation_Evidence.xlsx")
path_mx <- "FinCaf_Parameters_Mexico.xlsx"
path_model <- "FinCaf.R"
out_dir <- file.path("FinCaf_output", "Reproducibility", "Chapter_7", "Empirical_evidence")
stopifnot(file.exists(path_evidence), file.exists(path_mx), file.exists(path_model))
suppressPackageStartupMessages({library(readxl); library(dplyr)})
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
write_out <- function(x, filename) {
  write.csv(x, file.path(out_dir, filename), row.names = FALSE, na = "")
}

# 1. Independent Mexican physical observations: group mean totals / mean area.
# Source Table 3. Do not equate ratio of means with mean individual yields.
rr <- read_excel(path_evidence, sheet = "MX_Ramirez")
get_rr <- function(indicator, group_col) {
  z <- rr[[group_col]][rr$indicator == indicator]
  stopifnot(length(z) == 1L, is.finite(z))
  as.numeric(z)
}
rr_groups <- bind_rows(lapply(c("RR_ORG", "RR_CONV"), function(case) {
  col <- paste0(case, "_mean")
  val <- function(x) get_rr(x, col)
  data.frame(case_id = case, cultivated_ha = val("cultivated_area"),
    harvested_ha = val("harvested_area"), density_plants_ha = val("density"),
    reported_yield_cherry_kg_ha = val("reported_yield"),
    cherry_kg_farm = val("total_cherry"), total_days_farm = val("total_labor"),
    hired_days_farm = val("hired_labor"), family_days_farm = val("family_labor"),
    compost_kg_farm = val("compost"), mineral_kg_farm = val("chemical_fertilizer"))
})) %>% mutate(
  cherry_kg_ha_ratio = cherry_kg_farm / cultivated_ha,
  days_ha_ratio = total_days_farm / cultivated_ha,
  hired_share = hired_days_farm / total_days_farm,
  compost_kg_ha_ratio = compost_kg_farm / cultivated_ha,
  mineral_kg_ha_ratio = mineral_kg_farm / cultivated_ha,
  cherry_kg_harvested_ha_ratio = cherry_kg_farm / harvested_ha,
  days_harvested_ha_ratio = total_days_farm / harvested_ha)
write_out(rr_groups, "ramirez_observations.csv")

# 2. Compare reference labor schedule with observed group-level total days.
# Holding reference cultivation days constant; linear harvest scaling as in
# FinCaf's existing yield driver. No wage, fertilizer or shade changes.
# No assignment of organic/conventional groups to a particular typology.
# The 5:1 ratio is a FinCaf assumption, not a measured conversion in RR2026.
refs <- data.frame(reference_profile = c("RUSTIC", "TRAD_POLY"),
                   sheet = c("Cafe_rustic", "Cafe_trad_poly"))
meta <- read_excel(path_mx, sheet = "Profile_metadata")
ref_data <- bind_rows(lapply(seq_len(nrow(refs)), function(i) {
  z <- read_excel(path_mx, sheet = refs$sheet[i]) %>% filter(enterprise_id == "coffee")
  q <- function(mask) {
    values <- z$quantity_y5[which(mask %in% TRUE)]
    stopifnot(all(is.finite(values)))
    sum(values)
  }
  a <- meta[meta$profile_id == refs$reference_profile[i], , drop = FALSE]
  stopifnot(nrow(a) == 1L)
  ratio <- as.numeric(a$cherry_to_dry_parchment_ratio)
  stopifnot(is.finite(ratio), ratio > 0)
  data.frame(reference_profile = refs$reference_profile[i],
    reference_density = as.numeric(a$coffee_density_base_plants_ha),
    reference_parchment_kg_ha = q(z$econ_type == "income" & z$product == "cafe_arabica"),
    cherry_parchment_ratio = ratio,
    cultivation_days = q(z$input == "labor" & z$labor_group == "cultivation"),
    harvest_sort_days = q(z$input == "labor" & z$activity == "harvest_and_sorting"),
    total_days = q(z$input == "labor"))
}))
physical_check <- merge(rr_groups, ref_data, by = NULL) %>% mutate(
  reference_cherry_kg_ha = reference_parchment_kg_ha * cherry_parchment_ratio,
  yield_scaled_harvest_days = harvest_sort_days * cherry_kg_ha_ratio / reference_cherry_kg_ha,
  reference_core_days_at_yield = cultivation_days + yield_scaled_harvest_days,
  difference_days = reference_core_days_at_yield - days_ha_ratio,
  relative_difference = difference_days / days_ha_ratio,
  interpretation = "Diagnostic only; survey task scope unknown; ratio of means")
write_out(physical_check, "ramirez_reference_labor_comparison.csv")

# 3. Jaramillo published totals: arithmetic checks ONLY, not input-cost validation.
# No normalization of monetary amounts because the reported denominator is unresolved.
jv <- read_excel(path_evidence, sheet = "MX_Jaramillo")
get_jv <- function(k, group) {
  x <- jv[[group]][jv$indicator == k]
  stopifnot(length(x) == 1L, is.finite(x))
  as.numeric(x)
}
jv_check <- bind_rows(lapply(c("JV_OAX", "JV_PUE"), function(case) {
  val <- function(k) get_jv(k, case)
  data.frame(case_id = case, published_cost = val("production_cost"),
    published_cherry_income = val("cherry_income"),
    published_cherry_bcr = val("bcr_cherry"),
    recomputed_cherry_bcr = val("cherry_income") / val("production_cost"),
    operating_plus_fixed_minus_total = val("operating_total") + val("fixed_cost") - val("production_cost"),
    cost_basis = "Unresolved MXN denominator; do not infer price from income target")
}))
write_out(jv_check, "jaramillo_reported_account_check.csv")

# 4. Lalani reported annual cost replay in the existing financial kernel.
# Use a unit budget of quantity 1 and observed aggregate expenditure as price.
# Neutral purchase/sale share 1 is a BOOKKEEPING choice to let the kernel
# multiply quantities by prices. It is not evidence that these costs are paid
# or that all output was sold. Only gross_value_lcu is used in the outputs.
# Fixed costs contain depreciation AND finance; no extra loan or depreciation.
# This bypasses the workbook reader and physical modules deliberately.
# No claim of independent financial validation: costs are directly supplied.
# Associated product uses GRKS middle price as deterministic illustration.
fin <- new.env(parent = globalenv())
sys.source(path_model, envir = fin)
cs <- read_excel(path_evidence, sheet = "Lalani_costs")
lc <- read_excel(path_evidence, sheet = "Lalani_cases")
stopifnot(!anyDuplicated(cs[c("case_id", "category")]), all(is.finite(cs$mean)), all(cs$mean >= 0))
ledger_cost <- cs %>% transmute(case_id, category, cost_class,
  type = if_else(cost_class == "fixed", "fixed_cost", "variable_cost"),
  quantity = 1, unit_value = mean, input = "reported_cost", description = category,
  resource_use = "purchase", cash_cost_share = 1, paid_share_proxy = 0,
  family_share_proxy = 0, marketed_share = 1)
ledger_coffee <- lc %>% transmute(case_id, category = "coffee_cherry", cost_class = "income",
  type = "income", quantity = coffee_cherry_kg_ha, unit_value = coffee_base_USD_kg,
  input = "reported_output", description = category, resource_use = "purchase",
  cash_cost_share = 1, paid_share_proxy = 0, family_share_proxy = 0, marketed_share = 1)
ledger_assoc <- lc %>% filter(!is.na(associated_crop)) %>% transmute(case_id,
  category = associated_crop, cost_class = "income", type = "income",
  quantity = associated_kg_ha, unit_value = associated_price_mid, input = "reported_output",
  description = category, resource_use = "purchase", cash_cost_share = 1,
  paid_share_proxy = 0, family_share_proxy = 0, marketed_share = 1)
ledger <- bind_rows(ledger_cost, ledger_coffee, ledger_assoc)
stopifnot(all(is.finite(ledger$quantity)), all(is.finite(ledger$unit_value)), all(ledger$quantity >= 0))
valued <- fin$apply_resource_accounting(ledger)
stopifnot(all(abs(valued$gross_value_lcu - ledger$quantity * ledger$unit_value) < 1e-8))
replay <- valued %>% group_by(case_id) %>% summarise(
  listed_variable_cost_USD_ha = sum(gross_value_lcu[cost_class == "variable"]),
  listed_fixed_cost_USD_ha = sum(gross_value_lcu[cost_class == "fixed"]),
  gross_product_value_USD_ha = sum(gross_value_lcu[cost_class == "income"]),
  .groups = "drop") %>% left_join(lc %>% select(case_id,country,coffee_cherry_kg_ha,
    table2_variable_cost_USD_ha, NPV_mean_USD_ha), by = "case_id") %>% mutate(
  listed_total_cost_USD_ha = listed_variable_cost_USD_ha + listed_fixed_cost_USD_ha,
  table2_difference_USD_ha = listed_variable_cost_USD_ha - table2_variable_cost_USD_ha,
  illustrative_margin_USD_ha = gross_product_value_USD_ha - listed_total_cost_USD_ha,
  joint_cost_per_kg_coffee = listed_total_cost_USD_ha / coffee_cherry_kg_ha,
  status = "Reported-cost replay, not cash/economic split, not NPV validation")
# Printed reported costs are rounded, so allow up to 5 USD/ha residual.
known <- !is.na(replay$table2_variable_cost_USD_ha)
stopifnot(sum(known) == 6L, all(abs(replay$table2_difference_USD_ha[known]) <= 5))
write_out(valued %>% select(case_id,category,cost_class,quantity,unit_value,gross_value_lcu),
          "lalani_gross_value_replay.csv")
write_out(replay, "lalani_reported_budget_replay.csv")

cat("\nPartial physical benchmark (days/ha):\n")
print(as.data.frame(physical_check %>% select(case_id,reference_profile,days_ha_ratio,
  reference_core_days_at_yield,difference_days,relative_difference)),row.names=FALSE)
cat("\nLalani variable-cost subtotal check (USD/ha):\n")
print(as.data.frame(replay %>% filter(known) %>% select(case_id,listed_variable_cost_USD_ha,
  table2_variable_cost_USD_ha,table2_difference_USD_ha)),row.names=FALSE)
cat("\nThese are limited diagnostics. Full own-farm parameterizations require missing data.\n")
cat("Output folder: ",out_dir,"\n",sep="")
writeLines(capture.output(sessionInfo()),file.path(out_dir,"R_session_info.txt"))
