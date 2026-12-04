# Analysis code: secondary credentials and persistence of undergraduate STEM students

This folder contains the R code for the analyses reported in the manuscript. The student-level
enrollment data cannot be shared because they are protected student records.

## Files

| File | Purpose |
|---|---|
| `analysis.R` | The full analysis: cohort construction, credential arms, propensity score matching, models M1-M4 and M_clean, sensitivity analyses, outcome rates, and tests of differences by credential type. Writes tables as CSV files to `results/`. |
| `simulate_data.R` | Creates `synthetic_enrollment_data.csv`, a random data set with the same columns as the real data, so that the code can be run end to end. **The synthetic values are not real and the results will not match the manuscript.** |

## How to run

1. Put the data file in the `data/` directory (or change `DATA_FILE` at the top of `analysis.R`).
   To try the code without the real data, run `source("R/simulate_data.R")` first.
2. Run `source("R/analysis.R")`. On the synthetic data this takes about 15 seconds.
3. Output tables are printed and saved in `results/` (odds ratios for all models, sample sizes,
   covariate balance, sensitivity analyses, outcome rates with Wilson intervals, tests by credential type).

## Required input columns

One row per student per fall term: `Anonymous Student ID`, `Term` (e.g., 202110; the first four digits
are the academic year), `Academic_Class` ("01"-"04", "GR"), `Gender`, `Major1`, `Major2`, `Major3`,
`Minor1`, `Minor2`, `Minor3`, `SAT_Combined`, `New_SAT_Math`, `New_SAT_Read`,
`Math_Placement_DAT`, `Math_Placement_PT`, `ALEKS`.

## Software

R (>= 4.3) with the packages `tidyverse`, `readxl`, `MatchIt`, and `broom`. The manuscript reports the
exact versions used. Matching uses `MatchIt` (nearest neighbor, caliper 0.20 SD), so very small numerical
differences can occur with other `MatchIt` versions.
