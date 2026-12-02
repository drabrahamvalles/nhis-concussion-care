# Health Insurance and Concussion Evaluation in the NHIS

This study uses the National Health Interview Survey (NHIS) to ask whether adults who report symptoms consistent with a concussion differ in their likelihood of getting a professional evaluation, depending on their health insurance status at the time of the interview.

## Project status

In the 2023–2024 pilot, 139 eligible adults without health insurance gave a valid answer to the evaluation question. That unweighted count is below the prespecified threshold of 216, so the primary analysis will use NHIS 2023–2025, with 2023–2024 as a sensitivity analysis. The primary analysis has not been run yet.

## Run the pilot

1. Download the 2023 and 2024 Sample Adult CSV files from the [NHIS documentation page](https://www.cdc.gov/nchs/nhis/documentation/).
2. Put `adult23.csv` and `adult24.csv` in a folder called `data` at the root of the project.
3. Open `nhis-concussion-care.Rproj` in RStudio, open `01_run_pilot.R`, and click **Source**.

The script writes the pilot count and a summary of missing covariate data to `results/`. The reasoning behind the survey year choice is in [`results/survey_year_decision.md`](results/survey_year_decision.md).
## License

The analysis code is available under the [MIT License](LICENSE).
NHIS data are available from the National Center for Health Statistics.
