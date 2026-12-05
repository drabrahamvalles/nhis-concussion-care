# NHIS survey year decision

## Protocol rule (internal protocol v2: drafted December 2, 2026, before the pilot; closed December 3, 2026, after the pilot counts and before the primary analysis)

- Count, unweighted, eligible uninsured adults (`NOTCOV_A = 1`) with a valid `TBIEVAL_A` response (code 1 or 2) in 2023–2024, without tabulating yes and no answers by insurance.
- At least 216: keep 2023–2024 as the primary analysis.
- Fewer than 216: pool 2023–2025 as the primary analysis and repeat it in 2023–2024 as a sensitivity analysis.
- Fewer than 216 even with 2025: keep the three cycles and report the contrast if estimable.
- The threshold selects cycles; precision is judged by the 95% CI of the adjusted difference (maximum width 20 percentage points).

## Amendment v2.1 (December 5, 2026): derivation of 216

- n = 1.96² × 0.50 × 0.50 × 2.25 / 0.10² = 216.1, rounded to 216 (expected proportion 0.50, 95% confidence, ±10 percentage points, planning design effect 2.25, an assumption rather than an estimate).
- This derivation was the basis of the threshold but was not written in v2. Strict rounding up gives 217; no decision changes.

## Pilot, 2023–2024 (December 2, 2026)

- 139 eligible uninsured adults with a valid evaluation response (unweighted; `01_run_pilot.R`, `results/pilot_count.csv`).
- Because 139 < 216, the primary analysis uses 2023–2025 and the sensitivity analysis uses 2023–2024.

## Extension to 2025 (December 3, 2026)

- The scripted extension (`02_pilot_2025.R`) ran on 2026-12-03 at 16:32 UTC (`results/pilot_count_2025.csv`). An earlier console run on December 2 was not saved.
- The 2025 cycle added 61 adults, for 200 across 2023–2025. Because 200 < 216, the three cycles were kept, as the protocol specifies.

The draft and closed versions of protocol v2, amendment v2.1 and the consolidated record v2.2 are in `protocol/`.
