# Health Insurance and Concussion Evaluation in the NHIS

This study uses the National Health Interview Survey (NHIS) to estimate how often adults went without a professional evaluation after a blow or jolt to the head that caused concussion symptoms in the previous 12 months, comparing adults with and without health insurance at the time of the interview.

## Protocol and project status

The internal protocol (version 2) was drafted on December 2, 2026, before the pilot, and closed on December 3, 2026, after the pilot counts and before the primary analysis. It was not externally registered. The draft, the closed version, amendment v2.1 (derivation of the threshold of 216), the consolidated record v2.2 (chronology, deviations and post hoc analyses) and the closing record v2.3 (run dates and closure of the analysis) are in [`protocol/`](protocol/).

In the 2023–2024 pilot, 139 eligible uninsured adults gave a valid answer to the evaluation question, below the threshold of 216, so the 2025 cycle was added (61 more, 200 in total). The primary analysis uses 2023–2025; a sensitivity analysis uses 2023–2024. The survey-year decision is recorded in [`results/survey_year_decision.md`](results/survey_year_decision.md).

## Data

Download from the [NHIS documentation page](https://www.cdc.gov/nchs/nhis/documentation/) and save in a folder called `data/` at the project root:

- Sample Adult files: `adult23.csv`, `adult24.csv`, `adult25.csv`.
- Imputed family income files (10 implicates per year, used by scripts 11 and 17): `adultinc23.csv`, `adultinc24.csv`, `adultinc25.csv`.

Codebook versions used: 2023, 24 June 2024; 2024, 18 June 2025; 2025, 29 July 2026. NHIS files are not redistributed here.

## Software

R 4.5.3 with the packages `survey` (4.5), `detectseparation` (0.4.0) and `ggplot2` (4.0.2). Install them with `install.packages(c("survey", "detectseparation", "ggplot2"))`. Open `nhis-concussion-care.Rproj` and run every script from the project root. Each analysis script saves its `sessionInfo()` to `results/`.

## Scripts and outputs

Run in this order. Post hoc analyses were added after a simulated peer review using AI tools; scripts 15 and 17 were registered in protocol v2.2 before they were run; script 20 was added later and is documented in the closing record v2.3.

| Script | Purpose | Output used in |
|---|---|---|
| `01_run_pilot.R` | 2023–2024 pilot count (139), without outcome by insurance | Methods |
| `02_pilot_2025.R` | Extended pilot count (200), with checksums and run time | Methods |
| `02_audit_descriptives.R` | Descriptive audit (coverage history, crude estimates, indeterminate responses) | Supplement |
| `03_check_replicate_coverage.R` | Sample flow, covariate missingness, support by replicate | Tables S1, S3 |
| `04_run_primary_analysis.R` | Primary analysis, 2023–2025 | Table 1, Figure 1 |
| `05_run_sensitivity_2023_2024.R` | Sensitivity, 2023–2024 | Table 1, Figure 1 |
| `06_run_sensitivity_age_18_64.R` | Sensitivity, ages 18–64 | Table 1, Figure 1 |
| `08_run_additional_sensitivities.R` | Context and symptoms, observed income and employment, urbanicity, stable coverage; weighted characteristics; 2025 sample periods | Tables 1, S2, S4, S5, S6; Figure 1 |
| `10_run_year_contrasts.R` | Post hoc: year-specific and between-year contrasts (separate models by year) | Table S8 |
| `11_run_income_mi.R` | Post hoc: multiply imputed income (Rubin's rules) | Table S9, Figure 1 |
| `12_run_race_sensitivity.R` | Post hoc: race and Hispanic origin, 7 categories | Table S9, Figure 1 |
| `13_supplement_descriptives.R` | Coverage history, indeterminate screens, symptom profile, unadjusted estimates | Tables S1 (note), S2, S4, S7 |
| `15_run_any_gap_contrast.R` | Post hoc: any 12-month coverage gap vs insured all year | Table S9, Figure 1 |
| `16_check_variance.R` | Strata, PSUs, degrees of freedom, `mse = TRUE` check | Supplemental methods |
| `17_run_income_employment_mi.R` | Post hoc: multiply imputed income plus employment | Table S9, Figure 1 |
| `18_hispanic_descriptive.R` | Prespecified descriptive comparison by Hispanic ethnicity (NCHS reliability standards; not presented) | Supplemental results |
| `19_check_indeterminate.R` | Pattern of missing symptom items (interrupted interviews) | Table S1 (note) |
| `20_indeterminate_by_insurance.R` | Post hoc: indeterminate symptom screens by insurance status and year | Table S12 |
| `07_make_manuscript_table.R` | Builds Table 1 from saved results | `docs/` |
| `14_make_forest_plot.R` | Builds Figure 1 (PDF, TIFF, PNG) from saved results | `docs/` |
| `09_make_online_supplement.R` | Builds supplementary tables from saved results | `docs/` |

Scripts write aggregate results and fit logs to `results/`. Create `docs/` first with `dir.create("docs")`.

## How to cite

Citation metadata are in [`CITATION.cff`](CITATION.cff); on GitHub, use **Cite this repository**. The release cited in the manuscript (v1.0.0) is archived at Zenodo: https://doi.org/10.5281/zenodo.24960472.

## License

The analysis code is available under the [MIT License](LICENSE). NHIS data are available from the National Center for Health Statistics.
