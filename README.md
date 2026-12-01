# CPC351 Assignment 2

All project code belongs in this folder.

## Shared preparation

1. Put the eight **eLearn@USM** files, `cars_2019.csv` through `cars_2026.csv`, in `data/raw/`.
2. Open R with this `Code` folder as the working directory.
3. Run `source("assignment.R")`. Only base R is required.

The script checks yearly schemas, combines all eight files, preserves original values in `_raw` columns, normalizes whitespace and label case, parses ISO registration dates, and adds `year`, `region`, and `is_rakan_niaga`. It retains missing categories and identical transaction rows. Invalid dates and records outside 1 January 2019–31 October 2026 are excluded from the analysis dataset and exported separately. Valid dates that disagree with their source filename are retained and flagged for review. Unknown state labels are retained and flagged; no speculative aliases are applied.

Review the generated `outputs/cleaning_summary.csv`, `missing_values.csv`, `records_to_review.csv`, and `excluded_records.csv` before analysis. Missing-value counts describe the combined input before date exclusions. `fuel_labels_raw.csv` documents all original fuel labels before filtering. The cleaned dataset is saved as `outputs/cars_clean.csv` with missing values as empty fields and remains available as `cars` in the R session. When reloading the CSV into R, parse `date_reg` with `as.Date()` to restore its date type.

The supplied 2024 file uses day/month/year dates; the other files use ISO dates. Both are parsed explicitly, and the cleaned CSV uses ISO dates throughout. The `W.P.` prefix on federal territory names is removed to match the region lookup. Unknown state labels still require review. Source metadata: [JPJ vehicle registration catalogue](https://data.gov.my/data-catalogue/registration_transactions_car). Use the eLearn snapshot for analysis.

The preparation script has been run successfully on all eight supplied files: 5,714,802 rows retained, with no date exclusions, source-year mismatches, or unmapped states. Original labels remain available for the question-specific cleaning decisions.

## Group implementation sections

`assignment.R` contains numbered sections 1–5 matching the current assignment. Add your name to the owner field and implement your section below its TODOs. All sections use the same prepared `cars` dataset. Avoid changing the shared data in place when applying question-specific filters.

Q1 includes Rakan Niaga; Q2 filters Pulau Pinang and 2019–2021; Q3 excludes Rakan Niaga and uses the specified regions. Q4 owns justified fuel grouping and both count/share charts. Q5 owns the maker-country mapping and annual share changes. Keep 2026 labelled as January–October throughout.

Raw CSVs and generated outputs are included in the repository. The raw datasets and `outputs/cars_clean.csv` use Git LFS because of their size. Install Git LFS before cloning, then run `git lfs pull` if the CSVs contain pointer text instead of data. Save figures and result tables in `outputs/`. The final submission requires the R script and report; consult the brief for packaging requirements.
