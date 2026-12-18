# FinCaf scientific reproducibility

These scripts are optional. `FinCaf_master.R` does not source them. Run them from the repository root, with the distributed, unmodified parameter workbooks and `FinCaf.R`. Install `readxl`, `dplyr` and `tidyr` first.

## Chapter 6 — Mexican reference application

```r
source("Reproducibility/Chapter_6/FinCaf_Chapter6.R")
```

This runs the five existing-farm reference profiles at 1 ha, 20 years, 10% discount rate, Oaxaca wages and prices, without financing or land charges. It reproduces the year-5 accounts, the ICO comparable-cost benchmark, and the separate land, hired-labor and shaded-monoculture fertilizer sensitivities. The comparison uses the reported cost per dry-parchment quintal from ICO/COSA (2025), *Mexico's Coffee Value Chain*, Table 4.1.3, p. 28, divided by 57.5 kg. The proxy retains equipment depreciation and excludes post-harvest labor and annual plantation renovation allowances. It is an approximate benchmark, not a match of observed coffee typologies.

Outputs: `FinCaf_output/Reproducibility/Chapter_6/`.

| Published analysis | Output |
| --- | --- |
| Mature-year costs, labor, net incomes and discounted whole-farm returns | `reference_profiles.csv` |
| ICO comparison and signed deviations | `ico_benchmark.csv` |
| Coffee cost and enterprise composition | `coffee_cost_breakdown.csv`, `enterprise_benchmark.csv` |
| Land opportunity cost | `land_sensitivity.csv` |
| Hired labor shares | `labor_sensitivity.csv` |
| Alternative fertilizer programs and optional nitrogen response | `fertilizer_sensitivity_shaded.csv` |

The reference-profile file replaces the reference-case rows of the earlier V1/V2 comparison cited in development documentation. No superseded workbook is needed. The sensitivity switches default to TRUE. All outputs are regenerated; workbook edits will change the results.

## Chapter 7 — Verification and partial empirical evaluation

```r
source("Reproducibility/Chapter_7/FinCaf_Validation_Evidence_checks.R")
```

The accompanying `FinCaf_Validation_Evidence.xlsx` is the unchanged evidence workbook (renamed for publication). The script reproduces the reported Ramirez group observations and yield-adjusted labor comparisons, Jaramillo reported-account arithmetic and Lalani annual reported-budget replay. It retains the original accounting boundaries and caveats: the group ratios are not individual means, the Jaramillo monetary denominator is unresolved, and the Lalani replay supplies observed expenditure and does not validate NPV. Outputs: `FinCaf_output/Reproducibility/Chapter_7/Empirical_evidence/`.

```r
source("Reproducibility/Chapter_7/FinCaf_Combined_management.R")
```

This separately reconstructs the Chapter 7.3 illustrative A/B/C combined-management exercise using the international workbook (existing traditional polyculture, added banana and woody shade trees, 0.5 ha independent highland MILPA, 1,000 kg/farm-year organic supply limit). A retains the reference fertilizer program; B replaces coffee maintenance fertilizer with 1,500 kg compost/ha from year 4; C additionally enables the N response. The original follow-up scenario inherited an interactive scenario object that was not retained. The reconstruction excludes optional cover crops and apiculture because they were not established by the reported follow-up configuration. During release verification, the script executed successfully and all reconstructed scenarios matched the rounded documented checkpoints. The script saves these comparisons and warns if subsequent runs differ. This establishes reproducibility of the reported checkpoint to its documented precision, rather than recovery of every original interactive setting. Illustrative valuations are not Mexican reference prices. Outputs: `FinCaf_output/Reproducibility/Chapter_7/Combined_management/`.

## Software verification and historical regression

```r
source("Tests/FinCaf_tests.R")
```

The 21 acceptance checks use artificial valuations with the international template. They do not modify the input workbook. They are separate from empirical evaluation.

The controlled historical regression against the earlier calculation implementation is retained in the development archive rather than distributed here. Its reported results and interpretation remain in the documentation. It is not required for normal use or the above scripts.

Each reproducibility script records the R session information. Outputs are generated locally, not bundled with these scripts.
