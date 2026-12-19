# CPC351 Assignment 2

All project code belongs in this folder.

## Shared preparation

1. Put the eight **eLearn@USM** files, `cars_2019.csv` through `cars_2026.csv`, in `data/raw/`.
2. Open R with this `Code` folder as the working directory.
3. Run `source("assignment.R")`. Only base R is required.

The script checks yearly schemas, combines all eight files, preserves source values and provenance, parses registration dates, and adds `year`. Section 0 does not normalize maker, colour, fuel, or state labels and does not create regions; question-specific cleanup belongs in Sections 1–4. It retains missing categories and identical transaction rows. Invalid dates and records outside 1 January 2019–31 October 2026 are excluded from the analysis dataset and exported separately. Valid dates that disagree with their source filename are retained and flagged for review.

Review the generated `outputs/cleaning_summary.csv`, `missing_values.csv`, `records_to_review.csv`, and `excluded_records.csv` before analysis. Missing-value counts describe the combined input before date exclusions. Q4(a) prints the unique raw fuel labels and counts from the saved dataset. The combined date-filtered dataset is saved as `outputs/cars_clean.csv` with missing values as empty fields and remains available as `cars` in the R session. When reloading the CSV into R, parse `date_reg` with `as.Date()` to restore its date type.

The supplied 2024 file uses day/month/year dates; the other files use ISO dates. Both are parsed explicitly, and the CSV stores parsed dates in ISO form while preserving original date text in `date_reg_raw`. State aliases and regional mappings are handled in the relevant question sections. Source: [JPJ vehicle registration catalogue](https://data.gov.my/data-catalogue/registration_transactions_car). Use the eLearn snapshot for analysis.

The preparation script has been run successfully on all eight supplied files: 5,714,802 rows retained, with no date exclusions or source-year mismatches. State-label review is performed within Q1 and Q3.

## Group implementation sections

`assignment.R` contains numbered sections 1–5 matching the current assignment. Add your name to the owner field and implement your section below its TODOs. All sections use the same prepared `cars` dataset. Avoid changing the shared data in place when applying question-specific filters.

Q1 includes Rakan Niaga; Q2 filters Pulau Pinang and 2019–2021; Q3 excludes Rakan Niaga and uses the specified regions. Q4 owns justified fuel grouping and both count/share charts. Q5 owns the maker-country mapping and annual share changes. Keep 2026 labelled as January–October throughout.

## Run Question 1 and Question 2 without cleaning again

In RStudio (or a fresh R session), run Section 1 or Section 2 directly to reuse `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, both sections reuse the in-memory `cars` dataset instead.

- **Section 1** canonicalises office labels locally (`W.P.` prefix removed), verifies zero unknown state labels, counts registrations across all 16 state/federal territory JPJ offices plus `Rakan Niaga` for `2019–2026` (2026: January–October), and writes `outputs/q1_office_registrations_long.csv`, `outputs/q1_office_registrations_wide.csv`, `outputs/q1_office_registrations_heatmap.png`, and `outputs/q1_office_registrations_trends.png`.
- **Section 2** filters to the `Pulau Pinang` JPJ office (excluding `Rakan Niaga`) for `2019–2021`, normalises maker labels locally, checks for missing makers and 5th-place ties, and writes `outputs/q2_pulau_pinang_top5_brands.csv` and `outputs/q2_pulau_pinang_top5_brands.png`.

## Run Question 4 without cleaning again

In RStudio, select Section 4 through the Q4(a) inventory block to print the raw fuel labels. It reads only `year` and `fuel_raw` from the existing `outputs/cars_clean.csv`. It does not depend on the shared `cars` object. Do not source the whole file when you only want Q4, because Section 0 regenerates the combined dataset.

Q4(a) reads the saved CSV and prints each unique raw fuel label and count, its assigned group, and grouped totals. It groups `diesel_ng` with diesel, `greendiesel_ng` with green diesel, and `petrol_ng` with `petrol_lng` as Petrol + gas; `other` is Unclassified. Put the grouping justification in the report. Q4(b) writes annual counts/shares to `outputs/q4_annual_fuel.csv` and creates line plots in `outputs/q4_fuel_counts.png` and `outputs/q4_fuel_percentages.png`; each plot separates larger and smaller groups into panels with different y-axis scales. Percentages use all registrations, including Unclassified. These three Q4(b) outputs now use the current Q4(a) mapping. Q4(c) still needs the interpretation and dealership recommendation; the older `q4_fuel_mapping.csv`, `q4_summary.csv`, and `q4_findings.txt` files are stale and should not be used.

## Run Question 5 without cleaning again

In RStudio (or a fresh R session), run Section 5 directly to reuse `year` and `maker_raw` from the existing `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, Section 5 uses the in-memory `cars` dataset instead.

Section 5 normalises `maker_raw` locally (`toupper(trimws(gsub("[[:space:]]+", " ", maker_raw)))`), maps all 151 normalised makers to historical brand countries of origin (preserving `Unknown/Unclassified` in the annual denominator while excluding it from country gain/decline ranking), and writes `outputs/q5_maker_mapping.csv`, `outputs/q5_annual_country_share.csv`, `outputs/q5_country_share_change.csv`, and the three-panel annual share chart `outputs/q5_country_share.png`.

Raw CSVs and generated outputs are included in the repository. The raw datasets and `outputs/cars_clean.csv` use Git LFS because of their size. Install Git LFS before cloning, then run `git lfs pull` if the CSVs contain pointer text instead of data. Save figures and result tables in `outputs/`. The final submission requires the R script and report; consult the brief for packaging requirements.
