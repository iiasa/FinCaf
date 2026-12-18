# FinCaf

**A farm-level model for assessing the economics of ecosystem-based adaptation in smallholder coffee agroforestry systems**

FinCaf is a modular, activity-based financial and economic accounting model developed at the International Institute for Applied Systems Analysis (IIASA) within the SAbERES project. It links annual agronomic input-output schedules to financial accounts and enables users to assess individual or combined ecosystem-based adaptation (EbA) practices against a defined farm baseline.

The model distinguishes cash expenditures and sales receipts from the full economic value of farm resources and production, including family labor, internally sourced inputs and products retained for household consumption. It reports annual costs and revenues, investment requirements, resource use, discounted returns and financing gaps for specified management and economic scenarios.

FinCaf provides five reference profiles (rustic, traditional polyculture, commercial polyculture, shaded monoculture and full-sun monoculture) that are based on an extensive literature and data review, as well as an option to define a user-specific farm. The full-sun reference is a hypothetical smallholder comparator. The generalized parameter workbook supports international applications, while the Mexican workbook contains a reference economic parameterization with regional contexts.

**Model version:** 1.0.0

## 1. Model files

| File or directory | Purpose |
| --- | --- |
| `FinCaf.R` | Main model. Reads parameter inputs, calculates physical and financial accounts, and compares scenarios. |
| `FinCaf_master.R` | User-facing R script for selecting the workbook, specifying a farm and management scenarios, and running the model. |
| `FinCaf_Parameters.xlsx` | International parameter workbook, with reference agronomic schedules and fields for local economic inputs. |
| `FinCaf_Parameters_Mexico.xlsx` | Parameter workbook with the Mexican reference prices, labor assumptions and other monetary inputs. |
| `FinCaf.Rproj` | RStudio project file for opening the model folder as a working directory. |
| [`Documentation/`](Documentation/) | Model documentation and two supplementary companion workbooks. |
| [`Tests/`](Tests/) | Automated software acceptance tests. |
| [`Reproducibility/`](Reproducibility/) | Scripts and supporting evidence for reproducing the analyses in Chapters 6 and 7 of the documentation. |

The two parameter workbooks are alternative inputs; only one is selected per run. The companion workbooks in `Documentation/` provide supporting sources, calibration records and explanatory information. They are not required to run the model.

## 2. Getting started

Download the repository using **Code > Download ZIP** on GitHub and extract the contents into a local folder. Alternatively, clone the repository with Git. Keep the two R files and parameter workbooks together in the root of the extracted folder.

Install [R](https://www.r-project.org/) and, optionally, [RStudio](https://posit.co/download/rstudio-desktop/). FinCaf is run as an R script and does not require installation as an R package. Install the three required packages once, if they are not already available:

```r
install.packages(c("readxl", "dplyr", "tidyr"))
```

Open `FinCaf.Rproj` in RStudio. This sets the working directory to the model folder. If using R without RStudio, set the working directory to that folder manually. No personal file paths are required in the model scripts; leave `project_dir <- "."` in the master file when working in the project folder.

The reference reproducibility runs were tested under R 4.5.0 on Windows 11 with `readxl` 1.6.0, `dplyr` 1.2.1 and `tidyr` 1.3.2. These are the recorded versions for the documented runs, not prescribed minimum versions. The reproducibility scripts export R session information for each run.

## 3. Applying FinCaf

Open `FinCaf_master.R`. Sections 1–9 contain user settings, and Section 10 handles model execution and result exports. Users do not normally need to edit Section 10 or the main model (`FinCaf.R`).

### Run the Mexican reference example

The distributed master file is configured for an existing one-hectare traditional polyculture farm in Oaxaca, Mexico, over a 20-year horizon with a 10% illustrative discount rate. It includes the existing farm components specified in the workbook, without additional EbAs, independent crop parcels, financing or land charges. Optional density and nitrogen yield responses are disabled.

To run this example, save the master file and enter the following in the R console from the project root:

```r
source("FinCaf_master.R")
```

The master selects `FinCaf_Parameters_Mexico.xlsx` automatically when `application <- "Mexico"` is set in Section 1. In Section 2, `run_mode <- "input_check"` checks the active input requirements without calculating finance. Select `run_mode <- "run"` to calculate the results. Retain the original workbooks and work on separate copies when adapting the reference data. Preserve the operational filenames in each working folder.

### Compare a baseline and an intervention

To compare the reference farm with an intervention introducing additional banana plants, enable `run_action_comparison <- TRUE` in Section 2 and replace the example `action_changes` list in Section 9 with the following:

```r
action_changes <- list(
  include_perennials = "banana",
  eba_module_scales = c(banana = 1)
)
```

This selects one full banana reference module per coffee hectare, in addition to the farm's existing plants. The alternative inherits all other baseline settings. Check the inputs for both scenarios, then set `run_mode <- "run"`, save and source the master file again. Keep the currency, horizon, discount rate and accounting boundaries consistent when comparing scenarios. Examine the incremental financial results rather than interpreting the absolute NPV of the alternative as the benefit of the intervention.

### Adapt the model to other farms or countries

For an international application, set `application <- "international"` in Section 1. The master selects `FinCaf_Parameters.xlsx`. Enter the three-letter local currency code in the `farm` list in Section 3 and supply locally appropriate prices, wages, labor shares, marketed shares and other required inputs. The currency setting labels monetary values; it does not convert them.

Use `run_mode <- "input_check"` in Section 2 to identify missing active inputs, and complete them in the workbook or through the applicable scenario settings. See `START_HERE` in the selected workbook. Use `run_mode <- "run"` once the required inputs are available. For a user-defined farm, select `profile_id = "OWN_FARM"` in Section 3 and populate the corresponding activity and metadata worksheets, including `Cafe_own`, `Profile_metadata` and `Baseline_components`.

For workbook changes involving linked Excel prices, recalculate and save the workbook before running R. The model reads the saved formula values. Chapter 8 and Annex A of the documentation provide detailed application instructions, the worksheet directory and an overview of scenario controls.

## 4. Results

Results are available as R objects and, when `export_results <- TRUE`, are written locally to `FinCaf_output/`.

| Result | Location or R object |
| --- | --- |
| Missing local inputs | `FinCaf_output/local_inputs_required.csv` |
| Active activity inputs | `FinCaf_output/active_activity_inputs.csv` |
| Baseline results | `FinCaf_output/baseline/`, `out_baseline` |
| Alternative results (if enabled) | `FinCaf_output/action/`, `out_action` |
| Baseline–alternative comparison | `FinCaf_output/transition_comparison.csv`, `transition_annual.csv`, `transition_early_years.csv`, `transition` |

Inspect `out_baseline$combined_farm$finance_results` for the whole-farm financial indicators and `out_baseline$econ_long_farm` for annual activity-level results. In the exported scenario folders, `combined_farm_*` files describe the whole farm, `econ_long_farm.csv` records absolute whole-farm activities, and `econ_long.csv` describes coffee-side activities per coffee hectare. `crop_parcel_*` files describe an independent crop parcel, if selected. Chapter 5 explains the accounting boundaries and indicators.

The export also includes `FinCaf_result.rds`, which preserves the R result object. Repeated exports overwrite files with the same names, while unrelated files from earlier runs may remain. Use separate output folders or archive each run's results when comparing different applications. Generated outputs are not part of the repository and can be recreated locally.

## 5. Software verification and scientific reproducibility

The automated acceptance tests are separate from routine model applications. Run them with the distributed, unmodified international workbook:

```r
source("Tests/FinCaf_tests.R")
```

All 21 acceptance checks passed during release preparation. The reorganization of the Mexican parameter workbook also passed 61 numerical equivalence checks across reference profiles and combined-management scenarios.

The analyses described in Chapters 6 and 7 can be reproduced independently using the distributed workbooks and scripts:

```r
source("Reproducibility/Chapter_6/FinCaf_Chapter6.R")
source("Reproducibility/Chapter_7/FinCaf_Validation_Evidence_checks.R")
source("Reproducibility/Chapter_7/FinCaf_Combined_management.R")
```

All three scripts executed successfully during release verification, and the reconstructed Chapter 7 combined-management scenarios matched the rounded documented checkpoints. See [`Reproducibility/README.md`](Reproducibility/README.md) for the individual analyses and output files. These software tests and limited empirical diagnostics do not establish comprehensive independent empirical validation of the model.

## 6. Documentation and scope

The [model documentation](Documentation/FinCaf_Documentation.pdf) describes the scientific rationale, model architecture, physical parameterization, management options, financial methodology, Mexican reference application, empirical evaluation and practical workflow. The companion workbooks contain additional evidence and parameter provenance.

FinCaf is a deterministic scenario-based model. The reference profiles are constructed starting points rather than representative farm samples. Users should adapt assumptions to local conditions and assess the ecological suitability of the proposed practices separately. The model does not simulate process-based crop growth, explicit climate risks, household labor capacity, farmer adoption decisions or the probability of loan default.

## 7. Citation and contact

If you use FinCaf in research, please cite the software version and consult the model documentation when describing its methodology. Citation metadata is provided in [`CITATION.cff`](CITATION.cff).

**Suggested citation:** Lindner, S. (2026). *FinCaf* (Version 1.0.0) [Computer software]. International Institute for Applied Systems Analysis (IIASA).

**Contact:** Soeren Lindner, Exploratory Modeling of Human–Natural Systems (EM group), IIASA — Lindner@iiasa.ac.at.

## 8. Acknowledgment

FinCaf was developed within the SAbERES project with funding from the International Climate Initiative of Germany (IKI), under the SDSNA Sub-Grant Agreement 22-II_180 (grant agreement 23-152). The documentation and companion workbooks identify the scientific studies, surveys, regional project records and other evidence informing the model.

## 9. License

The FinCaf R software, including the master file, acceptance tests and reproducibility scripts, is licensed under the [MIT License](LICENSE).

The model documentation is distributed under the Creative Commons Attribution-NonCommercial 4.0 International (CC BY-NC 4.0) license stated in the report. The MIT software license does not extend to the parameter, companion or empirical evidence workbooks, or to third-party materials. Separate applicable reuse terms and source-specific rights must be respected.
