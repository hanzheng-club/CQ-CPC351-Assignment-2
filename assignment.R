# CPC351 Assignment 02 — run from the Code folder.
# Source: https://data.gov.my/data-catalogue/registration_transactions_car
# Use the frozen eLearn files, not downloads from the live catalogue.

# 0. Shared data preparation -------------------------------------------------
raw_dir <- file.path("data", "raw")
output_dir <- "outputs"
years <- 2019:2026
files <- file.path(raw_dir, paste0("cars_", years, ".csv"))
missing_files <- files[!file.exists(files)]
if (length(missing_files)) {
  stop("Place all eight eLearn CSVs in data/raw. Missing: ",
       paste(basename(missing_files), collapse = ", "))
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

required <- c("date_reg", "type", "maker", "model", "colour", "fuel", "state")
parts <- lapply(seq_along(files), function(i) {
  # Read as text so labels are preserved and yearly type inference cannot differ.
  x <- read.csv(files[i], colClasses = "character", na.strings = NULL,
                check.names = FALSE, strip.white = FALSE)
  names(x) <- tolower(trimws(sub("^\ufeff", "", names(x))))
  if (anyDuplicated(names(x))) stop("Repeated column names in ", files[i])
  if (!setequal(required, names(x))) {
    stop("Unexpected columns in ", files[i], "; expected: ", paste(required, collapse = ", "))
  }
    x <- x[required]
    x$source_file <- basename(files[i])
    x$source_year <- years[i]
    x$source_row <- seq_len(nrow(x))
    x
})
cars <- do.call(rbind, parts)
rm(parts)

# Keep original labels alongside cleaned values for traceability and Question 4.
for (column in required) {
  cars[[paste0(column, "_raw")]] <- cars[[column]]
  value <- trimws(gsub("[[:space:]]+", " ", cars[[column]]))
  value[value == ""] <- NA_character_
  cars[[column]] <- value
}
fuel_labels_raw <- as.data.frame(table(cars$fuel_raw, useNA = "ifany"),
                                 stringsAsFactors = FALSE)
names(fuel_labels_raw) <- c("fuel_raw", "registrations")
write.csv(fuel_labels_raw, file.path(output_dir, "fuel_labels_raw.csv"), row.names = FALSE)

for (column in c("maker", "model")) cars[[column]] <- toupper(cars[[column]])
for (column in c("type", "colour", "fuel")) cars[[column]] <- tolower(cars[[column]])
# No speculative spelling corrections, fuel regrouping, or missing-value imputation.

state_region <- c(
  "Perlis" = "Northern", "Kedah" = "Northern", "Pulau Pinang" = "Northern",
  "Perak" = "Northern", "Selangor" = "Central", "Kuala Lumpur" = "Central",
  "Putrajaya" = "Central", "Negeri Sembilan" = "Central",
  "Pahang" = "East coast", "Terengganu" = "East coast", "Kelantan" = "East coast",
  "Melaka" = "Southern", "Johor" = "Southern", "Sarawak" = "East Malaysia",
  "Sabah" = "East Malaysia", "Labuan" = "East Malaysia"
)
state_labels <- c(names(state_region), "Rakan Niaga")
cars$state <- sub("^W\\.P\\. +", "", cars$state, ignore.case = TRUE)
state_match <- match(tolower(cars$state), tolower(state_labels))
known_state <- !is.na(state_match)
cars$state[known_state] <- state_labels[state_match[known_state]]
cars$state_needs_review <- !known_state
cars$is_rakan_niaga <- !is.na(cars$state) & cars$state == "Rakan Niaga"
cars$region <- unname(state_region[cars$state])

# The supplied 2024 file uses day/month/year (confirmed by 13/1/2024 onward).
# Parse each distinct date once, rather than repeating work for every transaction.
dates <- unique(cars$date_reg)
parsed <- as.Date(rep(NA_character_, length(dates)))
for (date_format in c("%Y-%m-%d", "%d/%m/%Y")) {
  pattern <- if (date_format == "%Y-%m-%d") "^\\d{4}-\\d{2}-\\d{2}$" else "^\\d{1,2}/\\d{1,2}/\\d{4}$"
  selected <- which(!is.na(dates) & grepl(pattern, dates))
  value <- as.Date(dates[selected], format = date_format)
  # Round-trip validation catches impossible dates without dropping valid labels.
  valid <- !is.na(value) & gsub("(^|/)0", "\\1", format(value, date_format)) ==
    gsub("(^|/)0", "\\1", dates[selected])
  parsed[selected[valid]] <- value[valid]
}
cars$date_reg <- parsed[match(cars$date_reg, dates)]
valid_date <- !is.na(cars$date_reg)
cars$year <- as.integer(format(cars$date_reg, "%Y"))
cars$source_year_mismatch <- !is.na(cars$year) & cars$year != cars$source_year
in_scope <- valid_date & !is.na(cars$year) & cars$date_reg >= as.Date("2019-01-01") &
  cars$date_reg <= as.Date("2026-10-31")
cars$exclusion_reason <- ifelse(!valid_date, "Missing/invalid registration date",
                              ifelse(!in_scope, "Outside assignment date range", NA_character_))
in_scope[is.na(in_scope)] <- FALSE

# Every row is a transaction; identical visible records need not be duplicates.
# Preserve them. A reliable transaction ID would be needed for deduplication.
cleaning_summary <- do.call(rbind, lapply(years, function(y) {
  selected <- cars$source_year == y
  data.frame(source_year = y, loaded = sum(selected), retained = sum(selected & in_scope),
             excluded = sum(selected & !in_scope),
             source_year_mismatch = sum(selected & cars$source_year_mismatch),
             state_needs_review = sum(selected & cars$state_needs_review))
}))
missing_summary <- data.frame(column = required,
  missing = vapply(cars[required], function(x) sum(is.na(x)), integer(1)))
stopifnot(sum(cleaning_summary$loaded) == nrow(cars),
          all(cleaning_summary$loaded == cleaning_summary$retained + cleaning_summary$excluded),
          sum(fuel_labels_raw$registrations) == nrow(cars))
write.csv(cleaning_summary, file.path(output_dir, "cleaning_summary.csv"), row.names = FALSE)
write.csv(missing_summary, file.path(output_dir, "missing_values.csv"), row.names = FALSE)
write.csv(cars[!in_scope, ], file.path(output_dir, "excluded_records.csv"), row.names = FALSE)
write.csv(cars[cars$state_needs_review | cars$source_year_mismatch, ],
          file.path(output_dir, "records_to_review.csv"), row.names = FALSE)
cars <- cars[in_scope, ]
cars$exclusion_reason <- NULL
write.csv(cars, file.path(output_dir, "cars_clean.csv"), row.names = FALSE, na = "")
print(cleaning_summary)
message("Preparation finished. Review outputs before interpreting results. 2026 is January–October only.")

# 1. Registrations by state JPJ office (owner: __________) -------------------
# Input: cars. Include Rakan Niaga; review unknown state labels first.
# TODO: Count transactions by state and year for 2019–2026.
# TODO: Plot appropriate visual(s), labelled with counts, offices, and years.
# TODO: Save figure(s) in outputs; explain main patterns in the report.

# 2. Top five brands in Pulau Pinang (owner: __________) ---------------------
# Input: cars. Filter state == "Pulau Pinang" and year %in% 2019:2021.
# TODO: Count by maker within each year; define treatment of ties/missing makers.
# TODO: Select the top five for EACH year and plot the three-year comparison.

# 3. Favourite colour by region (owner: Tan Jia Hong) -------------------------
# Excluding cars in Rakan Niaga
q3_cars <- cars[!cars$is_rakan_niaga & !is.na(cars$region) & !is.na(cars$colour), ]

# Review unmapped states and missing colours
sum(cars$is_rakan_niaga)
sum(!cars$is_rakan_niaga & is.na(cars$region))
sum(!cars$is_rakan_niaga & is.na(cars$colour))

# Make a table with region as row, colour as column
reg_col_counts <- table(q3_cars$region, q3_cars$colour)

# Number of registered cars for each region and colour
reg_col_counts

# Find total cars in each region and calculate percentage of the color in each region
region_totals <- rowSums(reg_col_counts)
region_totals

reg_col_pct <- round((reg_col_counts / region_totals) * 100, 5)
reg_col_pct

# Check number of colours sharing the highest percentage in each region
apply(reg_col_pct, 1, function(x) sum(x == max(x)))

# Colour mapping so each bar matches the actual vehicle paint colour
colour_palette <- c(
  white = "grey96", black = "grey15", grey = "grey50", silver = "grey80",
  red = "firebrick3", blue = "steelblue3", brown = "sienna4", green = "forestgreen",
  orange = "darkorange2", yellow = "gold2", gold = "goldenrod3", purple = "mediumpurple3",
  maroon = "darkred", beige = "bisque2", pink = "hotpink2", titanium = "slategray4"
)

# Check every colour in the data has a palette entry
setdiff(colnames(reg_col_pct), names(colour_palette))

# Show the favourite colour with its percentage and counts
favourite <- function(row_name, full_name) {
  x <- reg_col_pct[row_name, ]
  top <- which.max(x)
  cat("The favourite colour in the ", full_name, " is ", names(top),
      " (", round(x[top], 2), "%, ", reg_col_counts[row_name, top],
      " of ", region_totals[row_name], " vehicles)\n", sep = "")
}

favourite("Northern", "Northern region of Peninsular Malaysia")
favourite("Central", "Central region of Peninsular Malaysia")
favourite("East coast", "East Coast region of Peninsular Malaysia")
favourite("Southern", "Southern region of Peninsular Malaysia")
favourite("East Malaysia", "East Malaysia region (Sarawak, Sabah and Labuan)")

# Shared y-axis limit so the five charts can be compared fairly
y_max <- ceiling(max(reg_col_pct) / 10) * 10

# Bigger bottom margin so the rotated colour names and x-axis title fit
par(mar = c(8, 4.5, 4, 1))

# 3a. Northern Region
northern <- sort(reg_col_pct["Northern", ], decreasing = TRUE)
bp <- barplot(northern, names.arg = tools::toTitleCase(names(northern)),
              xlab = "", ylab = "Registered Vehicles (%)",
              main = "3a. Vehicle Colour Distribution: Northern Region (2019-2026)",
              col = colour_palette[names(northern)], ylim = c(0, y_max), las = 2)
text(bp, northern, labels = round(northern, 2), pos = 3, cex = 0.7)
title(xlab = "Vehicle Colour", line = 6)

# 3b. Central Region
central <- sort(reg_col_pct["Central", ], decreasing = TRUE)
bp <- barplot(central, names.arg = tools::toTitleCase(names(central)),
              xlab = "", ylab = "Registered Vehicles (%)",
              main = "3b. Vehicle Colour Distribution: Central Region (2019-2026)",
              col = colour_palette[names(central)], ylim = c(0, y_max), las = 2)
text(bp, central, labels = round(central, 2), pos = 3, cex = 0.7)
title(xlab = "Vehicle Colour", line = 6)

# 3c. East Coast Region
east_coast <- sort(reg_col_pct["East coast", ], decreasing = TRUE)
bp <- barplot(east_coast, names.arg = tools::toTitleCase(names(east_coast)),
              xlab = "", ylab = "Registered Vehicles (%)",
              main = "3c. Vehicle Colour Distribution: East Coast Region (2019-2026)",
              col = colour_palette[names(east_coast)], ylim = c(0, y_max), las = 2)
text(bp, east_coast, labels = round(east_coast, 2), pos = 3, cex = 0.7)
title(xlab = "Vehicle Colour", line = 6)

# 3d. Southern Region
southern <- sort(reg_col_pct["Southern", ], decreasing = TRUE)
bp <- barplot(southern, names.arg = tools::toTitleCase(names(southern)),
              xlab = "", ylab = "Registered Vehicles (%)",
              main = "3d. Vehicle Colour Distribution: Southern Region (2019-2026)",
              col = colour_palette[names(southern)], ylim = c(0, y_max), las = 2)
text(bp, southern, labels = round(southern, 2), pos = 3, cex = 0.7)
title(xlab = "Vehicle Colour", line = 6)

# 3e. East Malaysia
east_malaysia <- sort(reg_col_pct["East Malaysia", ], decreasing = TRUE)
bp <- barplot(east_malaysia, names.arg = tools::toTitleCase(names(east_malaysia)),
              xlab = "", ylab = "Registered Vehicles (%)",
              main = "3e. Vehicle Colour Distribution: East Malaysia (2019-2026)",
              col = colour_palette[names(east_malaysia)], ylim = c(0, y_max), las = 2)
text(bp, east_malaysia, labels = round(east_malaysia, 2), pos = 3, cex = 0.7)
title(xlab = "Vehicle Colour", line = 6)

# 4. Non-petrol vehicle adoption (owner: __________) -------------------------
# Input: cars; fuel_labels_raw includes EVERY label before exclusions/cleaning.
# TODO: Document a raw-to-group mapping and justify ambiguous/rare fuel labels.
# TODO: Add fuel_group and explicitly define which categories count as non-petrol.
# TODO: Produce annual COUNT and PERCENTAGE visuals for 2019–2026.
# TODO: State each percentage denominator and treatment of unknown fuel types.
# TODO: Compare the two narratives and justify dealership inventory advice.
# Account for 2026's shorter observation period when comparing raw counts.

# 5. Brand country of origin (owner: __________) ----------------------------
# Input: cars$maker. Create an explicit maker-to-origin_country lookup.
# TODO: Justify at least TWO ambiguous/cross-owned brands and rare/unlisted makers.
# TODO: Join mapping without duplicating/dropping transactions; review unmapped makers.
# TODO: Plot annual shares of TOTAL registrations by origin_country, 2019–2026.
# TODO: Calculate 2026 minus 2019 share in percentage points; identify the
#       largest gain and steepest decline using numerical evidence.
# TODO: Cite mapping sources in this script and in the report.
