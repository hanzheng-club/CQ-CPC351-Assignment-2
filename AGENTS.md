# CPC351 Assignment 2

## Project and current status

- This repository is the working `Code` folder for CPC351/CPC351W Assignment 02, Semester 1, 2026/2027: Data Exploration and Visualisation.
- The assignment brief at `../CPC351_CPC351W_Assignment_02_v01.pdf` is the authority for question requirements. An older report is a layout reference only.
- Use the eight frozen eLearn files in `data/raw/cars_2019.csv` through `cars_2026.csv`. Never replace them with live portal downloads or edit the raw files.
- `assignment.R` contains shared preparation, Q1–Q2 scaffolds, Q3 regional colour analysis and charts, Q4(a)'s raw-label inventory/grouping, and Q4(b)'s annual line charts. Q4(c) and Q5 remain incomplete. Run Section 4 alone to reuse the saved CSV without executing preparation.
- Shared preparation combines all eight files, preserves source values and provenance, parses the supplied date formats, adds year, and filters to the assignment date range. It does not normalize maker, colour, fuel, or state labels or derive regions.
- The last verified preparation retained 5,714,802 registrations, with no exclusions or source-year mismatches. State mapping is now question-specific, so shared preparation has no unmapped-state result. Treat these totals as a baseline for the supplied files, not a target to force if inputs change.
- The cleaned dataset is `outputs/cars_clean.csv`; use CSV output, not RDS. Raw CSVs and the large cleaned CSV are tracked with Git LFS.
- 2026 covers January–October only. Label this limitation in figures and comparisons.

## Working tasks

Implement each task in its existing numbered section of `assignment.R`. Fill the section's owner field when a member is assigned; do not invent assignments.

| Section | Required work |
| --- | --- |
| 0. Shared preparation | Combine the eight files, preserve source values and provenance, parse dates, derive year, and retain cleaning summaries. Do not perform question-specific label normalization or mapping here. |
| 1. JPJ office registrations | Normalize/canonicalize office labels within a Q1 copy, then count registrations at every state JPJ office, including Rakan Niaga, for each year 2019–2026. Produce labelled visuals and explain patterns. |
| 2. Pulau Pinang brands | Normalize maker labels and the state filter within a Q2 copy. Identify and visualize the top five brands in Pulau Pinang for 2019–2021. Document ties and missing makers. |
| 3. Regional colour preferences | Normalize state and colour labels and map regions within a Q3 copy. Exclude Rakan Niaga. Identify each region's favourite colour across all eight years, with counts/shares, ties, and missing-colour handling. |
| 4. Non-petrol adoption | Inspect every unique raw fuel label and count in Q4(a), then decide and justify any analysis grouping there. Produce annual count and percentage visuals for 2019–2026, explain both narratives, and justify dealership inventory advice. Explicitly define categories and denominators. |
| 5. Brand country of origin | Create `origin_country` using a documented maker mapping. Justify at least two ambiguous/cross-owned brands plus rare/unlisted brands. Plot annual percentages of total registrations, and identify the largest gain and steepest decline from 2019 to 2026 with numerical evidence and percentage-point changes. Cite mapping sources. |

Required Q3 regions:

- Northern: Perlis, Kedah, Pulau Pinang, Perak.
- Central: Selangor, Kuala Lumpur, Putrajaya, Negeri Sembilan.
- East coast: Pahang, Terengganu, Kelantan.
- Southern: Melaka, Johor.
- East Malaysia: Sarawak, Sabah, Labuan.

## Working rules

1. Keep all code inside this `Code` folder. **All R code must live in the single script `assignment.R`**, including helpers, checks, mappings, and question implementations. Do not create separate R scripts, R Markdown files, notebooks, or external R test files.
2. Read the existing script, README, and relevant question requirements before editing. Make the smallest change that completes the assigned task; preserve other members' work.
3. Put new analysis in its corresponding numbered section. Keep shared preparation in Section 0. Prefer base R; add packages only when needed, document them, and do not install packages automatically during script execution.
4. Treat the prepared `cars` dataset as shared input. Keep Section 0 limited to shared file/schema handling, provenance, date parsing, year derivation, and date-range checks. Put all question-specific cleaning, normalization, filtering, and mapping inside that numbered section using a local copy; never mutate shared `cars` for one question.
5. Do not change earlier sections, shared helpers, column names/types, or output formats merely to simplify a new section. If a genuine shared bug requires a correction, keep it scoped, explain the reason, and verify every affected section.
6. Retain identical visible transaction rows unless reliable evidence establishes duplicate transactions. Do not guess missing values or silently regroup ambiguous labels.
7. Preserve original labels in `_raw` columns. Keep mappings and printed analysis outputs concise; put grouping, exclusion, tie, and denominator justifications in the report, not as rationale text embedded in code.
8. For Q4(a), derive the list of fuel labels from the supplied eight-year dataset and form category groupings and justifications from those observed labels and the assignment context. Do not use external website metadata as the authority for defining or validating fuel groups. Clearly distinguish observed label text from any inference about the underlying fuel technology; document uncertain or rare labels as such rather than presenting guesses as facts.
9. Save figures and tables under `outputs/`, using question-specific names such as `q2_top_brands.png`. New sections must not overwrite preparation outputs or another question's files.
10. Keep figure titles, legends, axes, units, and reporting years clear. Report findings from actual outputs; do not invent results or claim scaffolded work is finished.
11. Update README instructions when workflow or dependencies change. Preserve Git LFS tracking for large CSVs. Commit and push when the user requests it.

## Verification and protection of previous implementations

**New implementations must not affect the behavior or results of previously working code.** An intended change to an earlier result must be explained as an explicit correction, not introduced as an unnoticed side effect.

Before implementation:

- Inspect `git status` and the diff to identify existing user/member changes.
- Record the existing preparation summaries and relevant completed-question totals, tables, and output files as the comparison baseline.
- Identify any shared objects or helpers the change could affect.

After an R implementation:

1. Check syntax with `Rscript --vanilla -e "invisible(parse('assignment.R'))"` from this folder.
2. Run the complete script in a fresh R session with `Rscript --vanilla assignment.R`, so sections cannot depend on objects left in an interactive session. If a required package or input is unavailable, state exactly what could not be verified.
3. Keep meaningful assertions in `assignment.R`. Verify loaded = retained + excluded, Q4's raw-label inventory accounts for fuel values including missing labels, and no joins accidentally multiply or drop registrations.
4. Compare the new preparation summaries and every previously completed question's results with the baseline. Unrelated row counts, totals, mappings, denominators, and output contents must remain unchanged. Compare CSV values rather than modification timestamps.
5. Check each new section against its task: correct year/state filters, Rakan Niaga handling, required regions, tie policy, missing-value policy, and stated percentage denominator. Shares should sum to 100% within the defined population, allowing floating-point tolerance.
6. Inspect generated figures for readable labels, correct units, and the partial-2026 caveat. Confirm output files from earlier sections were not overwritten or removed.
7. Review the diff for unintended earlier-section changes and run `git diff --check`. Report what was verified and any unresolved limitation. Documentation-only edits need a content/diff review; they do not require regenerating the large dataset.
