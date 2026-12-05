# Health Insurance and Concussion Evaluation in the NHIS

This study uses the National Health Interview Survey (NHIS) to estimate how often adults went without a professional evaluation after a blow or jolt to the head that caused symptoms consistent with a concussion in the previous 12 months. We compare adults with and without health insurance at the time of the interview.

## Project status

In the 2023–2024 pilot, 139 eligible adults without health insurance gave a valid answer to the evaluation question. That unweighted count was below the protocol threshold of 216, so we added the 2025 cycle. It contributed 61 more eligible adults without health insurance who gave a valid answer, bringing the total to 200. As the protocol specifies when the count stays below 216, we kept all three cycles. The protocol (drafted December 2 and closed December 3, 2026) and amendment v2.1, which records the derivation of 216, are in [`protocol/`](protocol/). The primary analysis used 2023–2025, and one sensitivity analysis used 2023–2024. The [primary analysis](results/primary_analysis.csv) and sensitivity results are in `results/`.

## Reproduce the 2023–2024 pilot

1. Download the 2023 and 2024 Sample Adult CSV files from the [NHIS documentation page](https://www.cdc.gov/nchs/nhis/documentation/).
2. Put `adult23.csv` and `adult24.csv` in a folder called `data` at the root of the project.
3. Open `nhis-concussion-care.Rproj` in RStudio, open `01_run_pilot.R`, and click **Source**.

The script reproduces the count of 139 and writes a summary of missing covariate data to `results/`. To reproduce the extended pilot, add `adult25.csv` to `data/` and run `02_pilot_2025.R`. It checks the original count and records the three-year total and run details in `results/`. The reasoning behind the survey year choice is in [`results/survey_year_decision.md`](results/survey_year_decision.md).

## Reproduce the main and sensitivity analyses

1. Download the 2025 Sample Adult CSV from the NHIS documentation page above and save it as `data/adult25.csv` alongside the 2023 and 2024 files.
2. In R, install the required packages with `install.packages(c("survey", "detectseparation"))`.
3. From the project root, run in this order:
   - `03_check_replicate_coverage.R`, `04_run_primary_analysis.R`, `05_run_sensitivity_2023_2024.R`, `06_run_sensitivity_age_18_64.R` and `08_run_additional_sensitivities.R` (analyses specified in the protocol).
   - `02_audit_descriptives.R` (descriptive audit of coverage history, crude estimates and indeterminate responses; writes to `results/02_audit/`).
   - `10_run_year_contrasts.R` (crude and adjusted year-specific contrasts), `11_run_income_mi.R` (multiply imputed income) and `12_run_race_sensitivity.R` (race and Hispanic origin). These three were added after peer review and are reported as post hoc. `11_run_income_mi.R` also needs the NHIS imputed income files saved as `data/adultinc23.csv`, `data/adultinc24.csv` and `data/adultinc25.csv`.
   - `13_supplement_descriptives.R` (coverage history, indeterminate screens, symptom profile and unadjusted estimates for the online supplement).

   The scripts write aggregate results and fit diagnostics to `results/`.
4. Create a `docs` folder in the project root (`dir.create("docs")`), then run `07_make_manuscript_table.R` and `09_make_online_supplement.R` to generate the Markdown tables from the saved results.

## How to cite

Citation metadata are in [`CITATION.cff`](CITATION.cff); on GitHub, use **Cite this repository**. Each release is archived on Zenodo.

## License

The analysis code is available under the [MIT License](LICENSE).
NHIS data are available from the National Center for Health Statistics.
