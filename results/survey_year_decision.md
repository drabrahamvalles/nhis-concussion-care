# NHIS survey year decision

- Decision date: December 2, 2026
- Pilot survey years: 2023–2024
- The pilot counted 139 eligible adults without health insurance who gave a valid response to `TBIEVAL_A`. This count was unweighted.
- The protocol set a threshold of 216 before the pilot. Since 139 was below that threshold, the primary analysis will use NHIS 2023–2025.
- The sensitivity analysis will use NHIS 2023–2024.

## Pilot extension to 2025

- December 2, 2026: The 2025 cycle added 61 eligible adults without health insurance who gave a valid answer, for a total of 200 across 2023–2025. Under protocol v2, the primary analysis retains all three years when the pooled count remains below 216.
- The pilot counted both valid evaluation responses together. It did not tabulate the yes and no responses by insurance coverage.
- The extension was first run in the R console. `02_pilot_2025.R` reproduces it and records the run time, input file checksums, and R session details.
