# ============================================================================
# FinCaf_tests.R | Software acceptance checks
# Run from the FinCaf repository root: source("Tests/FinCaf_tests.R")
# Uses artificial valuations with the international parameter workbook.
# Tests the main model without modifying the workbook. Not empirical validation.
# ============================================================================
source("FinCaf.R")
path <- "FinCaf_Parameters.xlsx"
stopifnot(file.exists(path))

near <- function(x,y,tol=1e-6) {
  stopifnot(length(x)>0,length(y)>0,all(is.finite(x)),all(is.finite(y)),all(abs(x-y)<=tol*pmax(1,abs(x),abs(y))))
  invisible(TRUE)
}
expect_error <- function(expr, pattern=NULL) {
  result <- tryCatch({force(expr);NULL},error=function(e) conditionMessage(e))
  stopifnot(!is.null(result))
  if(!is.null(pattern)) stopifnot(grepl(pattern,result,ignore.case=TRUE))
  invisible(result)
}
scenario <- function(...) {
  a<-list(profile_id="TRAD_POLY",farm_state="existing",currency="XXX",illustrative_demo=TRUE)
  b<-list(...);a[names(b)]<-b
  do.call(fincaf_scenario,a)
}
run <- function(...) read_clean_fincaf(path,scenario(...))
qsum <- function(out,year,product=NULL,enterprise=NULL,module=NULL,input=NULL,type=NULL,parcel=NULL) {
  e<-out$econ_long_farm; j<-e$year==year
  if(!is.null(product)) j<-j&e$product==product
  if(!is.null(enterprise)) j<-j&e$enterprise_id==enterprise
  if(!is.null(module)) j<-j&e$module_id==module
  if(!is.null(input)) j<-j&e$input==input
  if(!is.null(type)) j<-j&e$type==type
  if(!is.null(parcel)) j<-j&e$parcel_id==parcel
  sum(e$quantity[j])
}
coffee_yield<-function(out,year) qsum(out,year,product="cafe_arabica",enterprise="coffee",type="income")
stock_at<-function(out,y) out$tree_stock_by_year$total_woody_shade_trees_ha[out$tree_stock_by_year$year==y]
read_sheet <- function(n) as.data.frame(readxl::read_excel(path,sheet=n,col_types="text"),stringsAsFactors=FALSE)
passed <- character(0); failures <- character(0)
test <- function(name,expr) {
  cat("\nTEST: ",name," ... ",sep="")
  tryCatch({force(expr);passed<<-c(passed,name);cat("PASS\n")},error=function(e){failures<<-c(failures,paste(name,conditionMessage(e),sep=": "));cat("FAIL: ",conditionMessage(e),"\n",sep="")})
}

# 1. Data completeness: the international workbook uses intentionally blank local
# values. These tests are written for the distributed international workbook.
test("strict input check rejects missing local valuation", {
  sc<-fincaf_scenario(profile_id="TRAD_POLY",farm_state="existing",currency="MXN")
  p<-fincaf_input_check(path,sc)
  stopifnot(nrow(p$issues)>0,any(p$issues$field=="unit_value"))
  expect_error(read_clean_fincaf(path,sc),"Local parameter inputs incomplete")
})

# 2. Compare the calibrated mature schedules under unchanged sourcing at 1 ha.
refs<-data.frame(id=c("RUSTIC","TRAD_POLY","COM_POLY","SHADED_MONO","SUN_MONO"),yield=c(400,517.5,800,1000,1000),labor=c(81,96,139,167,165),cacao=c(8,24,120,0,0),banana=c(250,500,875,0,0),companion_labor=c(2.43428571,5.58857143,16.8,0,0))
base_runs<-list()
for(i in seq_len(nrow(refs))) local({
  r<-refs[i,]
  test(paste("reference profile",r$id),{
    z<-run(profile_id=r$id);base_runs[[r$id]]<<-z
    near(coffee_yield(z,5),r$yield)
    near(qsum(z,5,enterprise="coffee",input="labor"),r$labor)
    near(qsum(z,5,product="cacao",type="income"),r$cacao)
    near(qsum(z,5,product="banana",type="income"),r$banana)
    near(qsum(z,5,input="labor")-r$labor,r$companion_labor)
    near(coffee_yield(z,1),r$yield)
    near(qsum(z,0,input="labor"),0)
    stopifnot(all(z$validation$pass),all(validate_baseline_invariance(z)$pass))
  })
})

test("local currency is label, no foreign conversion",{
  a<-run(currency="MXN");b<-run(currency="GTQ")
  near(a$npv,b$npv);stopifnot(a$currency=="MXN",b$currency=="GTQ",all(grepl("GTQ",b$finance_results$unit[b$finance_results$indicator=="npv_total_cost"])))
})

test("density sensitivity affects only selected coffee rows",{
  a<-run(coffee_density_target=1500,enable_density_yield_response=FALSE)
  b<-run(coffee_density_target=1500,enable_density_yield_response=TRUE)
  near(coffee_yield(a,5),517.5);near(coffee_yield(b,5),517.5*1.1)
  near(qsum(b,5,product="cacao",type="income"),24)
  near(qsum(b,5,product="banana",type="income"),500)
  near(b$density_factors$density_yield_multiplier,1.1)
})

test("existing companion inventory override is not a new investment",{
  z<-run(baseline_component_overrides=c(cacao=0,banana=35))
  near(qsum(z,5,product="cacao",type="income"),0)
  near(qsum(z,5,product="banana",type="income"),875)
  near(qsum(z,1,product="banana",input="plant"),0)
})

test("farm states: renovation vs new and one-time integrated MILPA",{
  r<-run(farm_state="renovation");n<-run(farm_state="new_establishment",include_milpa=TRUE)
  near(coffee_yield(r,1),0);near(coffee_yield(r,3),155.25)
  near(qsum(r,0,module="farm_setup",input="labor"),0)
  near(qsum(n,0,module="farm_setup",input="labor"),20)
  near(qsum(r,1,product="cacao",type="income"),24)
  near(qsum(n,1,product="cacao",type="income"),0)
  near(qsum(n,1,product="maiz",module="integrated_milpa",type="income"),2000)
  near(qsum(n,2,product="maiz",module="integrated_milpa",type="income"),0)
  near(stock_at(r,5),250);near(stock_at(n,5),0)
  retain<-run(farm_state="new_establishment",retain_existing_woody_on_new=TRUE,retain_existing_components_on_new=TRUE)
  near(stock_at(retain,5),250);near(qsum(retain,5,product="cacao",type="income"),24)
})

test("coffee-only fertilizer replacement and effective N isolation",{
  a<-run(profile_id="COM_POLY",enable_fertilizer_module=TRUE,fert_strategy="organic_only",fert_program_start_year=4,organic_total_kg_ha=1500,organic_recipe=c(compost=1),enable_n_yield_response=TRUE)
  b<-run(profile_id="COM_POLY",enable_fertilizer_module=TRUE,fert_strategy="organic_only",fert_program_start_year=4,organic_total_kg_ha=1500,organic_recipe=c(compost=1),enable_n_yield_response=TRUE,include_perennials=c("cacao","banana"),crop_parcel_profile="highland")
  near(qsum(a,5,enterprise="cacao",input="fertilizer",module="profile"),225)
  near(qsum(b,5,enterprise="cacao",input="fertilizer",module="profile"),225)
  near(qsum(b,5,enterprise="banana",input="fertilizer",module="profile"),175)
  near(qsum(b,5,enterprise="coffee",input="fertilizer",module="fertilizer_scenario"),1500)
  near(qsum(b,5,enterprise="coffee",input="fertilizer",module="profile"),0)
  near(a$n_response_table$n_eff_scen,b$n_response_table$n_eff_scen)
  near(a$n_response_table$n_yield_mult,b$n_response_table$n_yield_mult)
  near(a$n_response_table$n_eff_fertilizer_scen[a$n_response_table$year==5],1500*0.015*0.25)
})

test("Mineral nutrient target calculation and unknown full-sun response",{
  a<-run(enable_fertilizer_module=TRUE,fert_strategy="mineral_blended",fert_program_start_year=4,fert_target_N_kg_ha=90,fert_target_P2O5_kg_ha=12,fert_target_K2O_kg_ha=42)
  near(qsum(a,5,product="npk_18_12_06",input="fertilizer",enterprise="coffee"),100)
  near(qsum(a,5,product="urea_46_0_0",input="fertilizer",enterprise="coffee"),(90-18)/0.46)
  near(qsum(a,5,product="kcl_0_0_60",input="fertilizer",enterprise="coffee"),(42-6)/0.6)
  expect_error(run(profile_id="SUN_MONO",enable_n_yield_response=TRUE),"response|class")
})

test("farm organic supply and product-specific caps",{
  # 2 coffee ha: 1,616 kg coffee compost blend + 1,000 kg highland worm
  # compost on 2 crop ha in year 1. Add purchase-only banana material.
  sc<-scenario(area_ha=2,crop_parcel_profile="highland",crop_parcel_area_ha=2,include_perennials="banana",organic_on_farm_available_kg_farm=1000)
  z<-read_clean_fincaf(path,sc);a<-z$organic_fertilizer_allocation
  near(sum(a$on_farm_kg[a$year==1]),1000)
  stopifnot(all(a$on_farm_kg[a$requested_source=="purchase"]==0),all(z$validation$pass))
  near(a$requested_kg,a$on_farm_kg+a$purchased_kg)
  s<-read_sheet("Farm_organic_supply")
  s$quantity_y1[s$fertilizer_id=="on_farm_compost_blend"]<-"200"
  s$quantity_y1[s$fertilizer_id=="worm_compost"]<-"400"
  u<-read_clean_fincaf(path,sc,list(Farm_organic_supply=s));a<-u$organic_fertilizer_allocation
  near(sum(a$on_farm_kg[a$year==1 & a$fertilizer_id=="on_farm_compost_blend"]),200)
  near(sum(a$on_farm_kg[a$year==1 & a$fertilizer_id=="worm_compost"]),400)
  near(sum(a$on_farm_kg[a$year==1]),600)
  # Preparation follows actual internal mass, application remains unchanged.
  stopifnot(any(u$fertilizer_labor_diagnostics$role=="preparation" & u$fertilizer_labor_diagnostics$adjusted_days<u$fertilizer_labor_diagnostics$reference_days))
  p<-run(organic_source_by_product=c(on_farm_compost_blend="purchase"),organic_on_farm_available_kg_farm=0)
  near(sum(p$organic_fertilizer_allocation$on_farm_kg),0)
  near(sum(p$econ_long_farm$quantity[p$econ_long_farm$fertilizer_labor_role=="preparation"]),0)
})

test("all default perennial modules and conditional firewood",{
  ids<-c("cacao","banana","cardamom","woody_shade_trees","meliferous_species","lemon_persa","peach")
  x<-run(include_perennials=ids);y<-run(include_perennials=ids,harvest_firewood=TRUE,firewood_harvest_share=0.5)
  near(qsum(x,8,module="cacao",type="income"),200)
  near(qsum(x,8,module="banana",type="income"),875)
  near(qsum(x,8,module="cardamom",type="income"),280)
  near(qsum(x,8,module="cacao",input="labor"),18)
  near(qsum(x,8,module="banana",input="labor"),6)
  near(qsum(x,20,module="woody_shade_trees",type="income"),0)
  near(qsum(y,20,module="woody_shade_trees",type="income"),2160)
  near(stock_at(x,20)-stock_at(y,20),15)
  near(y$tree_accounting$firewood_harvested_trees_ha,15)
})

test("shade-tree management additions and capped replacement",{
  a<-run(shade_tree_management_target=280)
  near(stock_at(a,5),280);near(qsum(a,1,module="shade_tree_management_addition",input="plant"),30)
  b<-run(shade_tree_management_target=100,include_perennials="cacao",perennial_replacement_share=c(cacao=1))
  near(b$tree_accounting$mature_tree_removals_total_ha,250)
  near(stock_at(b,5),0)
})

test("apiary size independent of coffee area and fixed equipment",{
  a<-run(area_ha=1,include_apiculture=TRUE,apiculture_hives=10)
  b<-run(area_ha=2,include_apiculture=TRUE,apiculture_hives=10)
  c<-run(area_ha=2,include_apiculture=TRUE,apiculture_hives=20)
  near(qsum(a,5,module="apiculture",type="income"),250)
  near(qsum(b,5,module="apiculture",type="income"),250)
  near(qsum(c,5,module="apiculture",type="income"),500)
  near(qsum(c,5,module="apiculture",input="labor"),36)
  fix<-function(z) sum(z$econ_long_farm$quantity[z$econ_long_farm$module_id=="apiculture"&z$econ_long_farm$quantity_basis=="apiary_fixed"])
  near(fix(a),fix(b));near(fix(b),fix(c))
})

test("independent crop parcel rotation, area and marketed share",{
  a<-run(crop_parcel_profile="highland",crop_parcel_area_ha=2,crop_parcel_marketed_share_overrides=c(maiz=0.4))
  near(qsum(a,1,product="maiz",type="income",parcel="crop_parcel"),1660)
  near(qsum(a,3,product="maiz",type="income",parcel="crop_parcel"),0)
  near(qsum(a,6,product="maiz",type="income",parcel="crop_parcel"),1660)
  z<-a$econ_long_farm;z<-z[z$parcel_id=="crop_parcel"&z$year==1&z$type=="income"&z$product=="maiz",]
  near(sum(z$cash_income_lcu),0.4*sum(z$economic_income_lcu))
  near(a$combined_farm$total_area_ha,3)
  b<-run(crop_parcel_profile="lowland");near(qsum(b,1,product="maiz",type="income",parcel="crop_parcel"),2200);near(qsum(b,2,product="maiz",type="income",parcel="crop_parcel"),0)
})

test("land tenure and combined loan applied once",{
  a<-run(area_ha=2,crop_parcel_profile="highland",crop_parcel_area_ha=1,coffee_land_mode="purchase",coffee_land_price_lcu_ha=10000,crop_parcel_land_mode="opportunity",crop_parcel_land_price_lcu_ha=1000,land_purchase_terminal_value_fraction=0.8,financing_mode="transition_loan",loan_start_year=3,loan_horizon_years=10)
  f<-a$combined_farm$cashflow_cash_total; e<-a$econ_long_farm
  near(sum(e$cash_cost_lcu[e$description=="land_acquisition"]),20000)
  near(sum(e$cash_income_lcu[e$description=="land_terminal_asset_value"]),16000)
  near(sum(e$cash_cost_lcu[e$description=="land_opportunity_cost"]),0)
  near(sum(e$economic_cost_lcu[e$description=="land_opportunity_cost"]),20000)
  near(sum(f$loan_lcu),sum(f$total_cost_lcu[f$year%in%0:2]))
  near(sum(f$loan_lcu),sum(f$loan_principal_repayment_lcu))
  near(sum(f$loan_interest_lcu[f$year<3]),0)
  near(sum(a$crop_parcel$cashflow_cash_total$loan_lcu),0)
  near(sum(a$combined_farm$cashflow_economic_total$loan_lcu),0)
})

test("own farm and own EbA / own independent parcel fixtures",{
  # Deliberately artificial, sparse templates; all unused quantities set 0.
  pm<-read_sheet("Profile_metadata");i<-pm$profile_id=="OWN_FARM"
  pm$coffee_density_base_plants_ha[i]<-"1000";pm$shade_tree_density_base_trees_ha[i]<-"0"
  pm$market_form[i]<-"fresh_cherry";pm$mature_reference_year[i]<-"5";pm$default_farm_state[i]<-"existing"
  pm$labor_context_id[i]<-"LOCAL";pm$price_context_id[i]<-"LOCAL"
  cf<-read_sheet("Cafe_own");qc<-paste0("quantity_y",0:20);cf[qc]<-"0"
  j<-which(cf$econ_type=="income" & !is.na(cf$product) & cf$product=="cafe_arabica")[1]
  cf[j,paste0("quantity_y",5:20)]<-"1000";cf$market_form[j]<-"fresh_cherry";cf$unit[j]<-"LCU/kg";cf$unit_quantity[j]<-"kg fresh cherry/ha"
  ow<-read_sheet("EBA_own");ow[qc]<-"0";j<-which(ow$econ_type=="income")[1];ow[j,paste0("quantity_y",5:20)]<-"100"
  ow$enterprise_id[j]<-"test_product";ow$product[j]<-"test_product";ow$market_form[j]<-"fresh_fruit";ow$parcel_id[j]<-"coffee_parcel";ow$quantity_basis[j]<-"coffee_hectare"
  cp<-read_sheet("Crop_parcel_own");cp[qc]<-"0";j<-which(cp$econ_type=="income")[1];cp[j,"quantity_y1"]<-"200";cp$enterprise_id[j]<-"maize";cp$parcel_id[j]<-"crop_parcel";cp$quantity_basis[j]<-"crop_parcel_hectare"
  z<-read_clean_fincaf(path,scenario(profile_id="OWN_FARM",include_own_ebas="own_eba_01",crop_parcel_profile="own_parcel",organic_on_farm_available_kg_farm=0),list(Profile_metadata=pm,Cafe_own=cf,EBA_own=ow,Crop_parcel_own=cp))
  near(coffee_yield(z,5),1000);near(qsum(z,5,product="test_product",type="income"),100);near(qsum(z,1,product="maiz",type="income",parcel="crop_parcel"),200)
})

test("NPV, IRR and payback arithmetic",{
  near(npv_series(0:1,c(-100,110),0.1),0)
  near(irr_analysis(c(-100,110))$value,10)
  stopifnot(irr_analysis(c(-100,300,-150))$status=="multiple_roots_possible")
  near(simple_payback_year(0:3,c(-100,20,90,10)),2)
})

test("baseline-to-action incremental accounting",{
  a<-run();b<-run(include_perennials="banana");x<-fincaf_compare_transition(a,b)
  near(x$annual_incremental$incremental_project_net_lcu,x$annual_incremental$incremental_benefit_lcu-x$annual_incremental$incremental_cost_lcu)
})

cat("\n================ TEST SUMMARY ================\nPassed: ",length(passed),"\nFailed: ",length(failures),"\n",sep="")
if(length(failures)) {cat(paste(failures,collapse="\n"),"\n");stop("Acceptance checks failed. Review messages before treating the release as verified.",call.=FALSE)}
cat("All implementation checks passed. This is software verification, not empirical validation.\n")
