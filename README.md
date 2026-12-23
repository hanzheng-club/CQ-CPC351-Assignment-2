# CPC351 Assignment 2

All project code belongs in this folder.

## Shared preparation

1. Put the eight **eLearn@USM** files, `cars_2019.csv` through `cars_2026.csv`, in `data/raw/`.
2. Open R with this `Code` folder as the working directory.
3. Run `source("assignment.R")`. Only base R is required.

The script checks yearly schemas, combines all eight files, preserves source values and provenance, parses registration dates, and adds `year`. Section 0 does not normalize maker, colour, fuel, or state labels and does not create regions; question-specific cleanup belongs in Sections 1–5. It retains missing categories and identical transaction rows. Invalid dates and records outside 1 January 2019–31 October 2026 are excluded from the analysis dataset and exported separately. Valid dates that disagree with their source filename are retained and flagged for review.

Review the generated `outputs/cleaning_summary.csv`, `missing_values.csv`, `records_to_review.csv`, and `excluded_records.csv` before analysis. Missing-value counts describe the combined input before date exclusions. Q4(a) prints the unique raw fuel labels and counts from the saved dataset. The combined date-filtered dataset is saved as `outputs/cars_clean.csv` with missing values as empty fields and remains available as `cars` in the R session. When reloading the CSV into R, parse `date_reg` with `as.Date()` to restore its date type.

The supplied 2024 file uses day/month/year dates; the other files use ISO dates. Both are parsed explicitly, and the CSV stores parsed dates in ISO form while preserving original date text in `date_reg_raw`. State aliases and regional mappings are handled in the relevant question sections. Source: [JPJ vehicle registration catalogue](https://data.gov.my/data-catalogue/registration_transactions_car). Use the eLearn snapshot for analysis.

The preparation script has been run successfully on all eight supplied files: 5,714,802 rows retained, with no date exclusions or source-year mismatches. State-label review is performed within Q1 and Q3.

## Group implementation sections

`assignment.R` contains numbered sections 1–5 matching the current assignment. Add your name to the owner field and implement your section below its TODOs. All sections use the same prepared `cars` dataset. Avoid changing the shared data in place when applying question-specific filters.

Q1 includes Rakan Niaga; Q2 filters Pulau Pinang and 2019–2021; Q3 excludes Rakan Niaga and uses the specified regions. Q4 owns justified fuel grouping and both count/share charts. Q5 owns the maker-country mapping and annual share changes. Keep 2026 labelled as January–October throughout.

## Run Question 1 and Question 2 without cleaning again

In RStudio (or a fresh R session), run Section 1 or Section 2 directly to reuse `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, both sections reuse the in-memory `cars` dataset instead.

- **Section 1** canonicalises office labels locally (`W.P.` prefix removed), verifies zero unknown state labels, counts registrations across all 16 state/federal territory JPJ offices plus `Rakan Niaga` for `2019–2026` (2026: January–October), and writes `outputs/q1_office_registrations_long.csv`, `outputs/q1_office_registrations_wide.csv`, `outputs/q1_office_registrations_heatmap.png`, and `outputs/q1_office_registrations_trends.png`.
- **Section 2** filters to the `Pulau Pinang` JPJ office (excluding `Rakan Niaga`) for `2019–2021`, normalises maker labels locally, checks for missing makers and 5th-place ties, prints each leading brand's nationwide Rakan Niaga share, and writes `outputs/q2_pulau_pinang_top5_brands.csv` and `outputs/q2_pulau_pinang_top5_brands.png`.

## Run Question 3 without cleaning again

In RStudio (or a fresh R session), run Section 3 directly to reuse `state_raw` and `colour_raw` from the existing `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, Section 3 uses the in-memory `cars` dataset instead.

Section 3 normalizes state and colour labels locally, maps the 16 state/federal territory JPJ offices to the five required regions (Northern, Central, East coast, Southern, East Malaysia), excludes `Rakan Niaga`, checks for unmapped states, missing colours, and favourite-colour ties, and writes `outputs/q3_regional_colour_summary.csv` and the compact six-panel figure `outputs/q3_regional_colours.png` (2019–2026*, where 2026 covers January–October only).

## Run Question 4 without cleaning again

In RStudio (or a fresh R session), run Section 4 directly to reuse `year` and `fuel_raw` from the existing `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, Section 4 uses the in-memory `cars` dataset instead.

Q4(a) inventories every unique raw fuel label and count, applies the analysis grouping (`diesel_ng` with Diesel, `greendiesel_ng` with Green diesel, `petrol_ng` and `petrol_lng` as Petrol + gas, and `other`/missing as Unclassified), and prints raw counts, group totals, and label-to-group mappings. Q4(b) writes annual counts and percentage shares (denominator: all retained registrations in each year, including Unclassified) to `outputs/q4_annual_fuel.csv` and creates three-panel line charts in `outputs/q4_fuel_counts.png` and `outputs/q4_fuel_percentages.png` separating `Petrol only`, mid-tier non-petrol groups, and rare/unclassified groups onto distinct y-axis scales. Q4(c) prints an annual fuel-mix table and key 2019–2025–2026* shifts to support the report's count-vs-share comparison and dealership inventory recommendation.

## Run Question 5 without cleaning again

In RStudio (or a fresh R session), run Section 5 directly to reuse `year` and `maker_raw` from the existing `outputs/cars_clean.csv` without rerunning Section 0. When the full `assignment.R` script is sourced, Section 5 uses the in-memory `cars` dataset instead.

Section 5 normalizes `maker_raw` locally (`toupper(trimws(gsub("[[:space:]]+", " ", maker_raw)))`), maps all 151 normalized makers to historical brand countries of origin (preserving `Unknown/Unclassified` in the annual denominator while excluding it from country gain/decline ranking), prints the raw/normalised maker counts, brand-level share changes and an MG/Volvo sensitivity check, and writes `outputs/q5_maker_mapping.csv`, `outputs/q5_annual_country_share.csv`, `outputs/q5_country_share_change.csv`, and the three-panel annual share chart `outputs/q5_country_share.png` (2019–2026*, where 2026 covers January–October only).

Raw CSVs and generated outputs are included in the repository. The raw datasets and `outputs/cars_clean.csv` use Git LFS because of their size. Install Git LFS before cloning, then run `git lfs pull` if the CSVs contain pointer text instead of data. Save figures and result tables in `outputs/`. The final submission requires the R script and report; consult the brief for packaging requirements.
