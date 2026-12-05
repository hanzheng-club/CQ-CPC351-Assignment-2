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

# Preserve the source values. Label cleanup and mappings belong in the relevant
# question section, where their choices and effects can be reviewed.
for (column in required) {
  cars[[paste0(column, "_raw")]] <- cars[[column]]
}

# The supplied 2024 file uses day/month/year (confirmed by 13/1/2024 onward).
# Parse each distinct date once, rather than repeating work for every transaction.
date_text <- trimws(cars$date_reg)
date_text[!is.na(date_text) & date_text == ""] <- NA_character_
dates <- unique(date_text)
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
cars$date_reg <- parsed[match(date_text, dates)]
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
             source_year_mismatch = sum(selected & cars$source_year_mismatch))
}))
is_blank <- function(x) is.na(x) | trimws(x) == ""
missing_summary <- data.frame(column = required,
  missing = vapply(cars[required], function(x) sum(is_blank(x)), integer(1)))
stopifnot(sum(cleaning_summary$loaded) == nrow(cars),
          all(cleaning_summary$loaded == cleaning_summary$retained + cleaning_summary$excluded))
write.csv(cleaning_summary, file.path(output_dir, "cleaning_summary.csv"), row.names = FALSE)
write.csv(missing_summary, file.path(output_dir, "missing_values.csv"), row.names = FALSE)
write.csv(cars[!in_scope, ], file.path(output_dir, "excluded_records.csv"), row.names = FALSE)
write.csv(cars[cars$source_year_mismatch, ],
          file.path(output_dir, "records_to_review.csv"), row.names = FALSE)
cars <- cars[in_scope, ]
cars$exclusion_reason <- NULL
write.csv(cars, file.path(output_dir, "cars_clean.csv"), row.names = FALSE, na = "")
print(cleaning_summary)
message("Preparation finished. Review outputs before interpreting results. 2026 is January–October only.")

# 1. Registrations by state JPJ office (owner: __________) -------------------
# State cleanup belongs here so Section 0 preserves the original office labels.
q1_data <- cars
q1_offices <- c("Johor", "Kedah", "Kelantan", "Melaka", "Negeri Sembilan",
                "Pahang", "Perak", "Perlis", "Pulau Pinang", "Sabah", "Sarawak",
                "Selangor", "Terengganu", "Kuala Lumpur", "Labuan", "Putrajaya",
                "Rakan Niaga")
q1_state <- trimws(gsub("[[:space:]]+", " ", q1_data$state))
q1_state[!is.na(q1_state) & q1_state == ""] <- NA_character_
q1_state <- sub("^W\\.P\\. +", "", q1_state, ignore.case = TRUE)
q1_state_match <- match(tolower(q1_state), tolower(q1_offices))
q1_known_state <- !is.na(q1_state_match)
q1_data$state[q1_known_state] <- q1_offices[q1_state_match[q1_known_state]]
q1_data$state[!q1_known_state] <- q1_state[!q1_known_state]
q1_data$state_needs_review <- !q1_known_state
# TODO: Include Rakan Niaga; review unknown state labels before counting.
# TODO: Count transactions by state and year for 2019–2026.
# TODO: Plot appropriate visual(s), labelled with counts, offices, and years.
# TODO: Save figure(s) in outputs; explain main patterns in the report.

# 2. Top five brands in Pulau Pinang (owner: __________) ---------------------
# Normalize maker labels here; shared data retains the source spelling and case.
q2_data <- cars
q2_data$maker <- trimws(gsub("[[:space:]]+", " ", q2_data$maker))
q2_data$maker[!is.na(q2_data$maker) & q2_data$maker == ""] <- NA_character_
q2_data$maker <- toupper(q2_data$maker)
q2_data$state <- trimws(gsub("[[:space:]]+", " ", q2_data$state))
q2_data$state[!is.na(q2_data$state) & q2_data$state == ""] <- NA_character_
q2_data$state <- sub("^W\\.P\\. +", "", q2_data$state, ignore.case = TRUE)
# TODO: Filter case-insensitive state == "Pulau Pinang" and year %in% 2019:2021.
# TODO: Count by maker within each year; define treatment of ties/missing makers.
# TODO: Select the top five for EACH year and plot the three-year comparison.

# 3. Favourite colour by region (owner: Tan Jia Hong) -------------------------
# Keep state and colour cleanup in this question's copy of the prepared data.
q3_data <- cars
q3_data$state <- trimws(gsub("[[:space:]]+", " ", q3_data$state))
q3_data$state[!is.na(q3_data$state) & q3_data$state == ""] <- NA_character_
q3_data$state <- sub("^W\\.P\\. +", "", q3_data$state, ignore.case = TRUE)
q3_region_lookup <- c(
  "Perlis" = "Northern", "Kedah" = "Northern", "Pulau Pinang" = "Northern",
  "Perak" = "Northern", "Selangor" = "Central", "Kuala Lumpur" = "Central",
  "Putrajaya" = "Central", "Negeri Sembilan" = "Central",
  "Pahang" = "East coast", "Terengganu" = "East coast", "Kelantan" = "East coast",
  "Melaka" = "Southern", "Johor" = "Southern", "Sarawak" = "East Malaysia",
  "Sabah" = "East Malaysia", "Labuan" = "East Malaysia"
)
q3_state_labels <- c(names(q3_region_lookup), "Rakan Niaga")
q3_state_match <- match(tolower(q3_data$state), tolower(q3_state_labels))
q3_known_state <- !is.na(q3_state_match)
q3_data$state[q3_known_state] <- q3_state_labels[q3_state_match[q3_known_state]]
q3_data$region <- unname(q3_region_lookup[q3_data$state])
q3_data$is_rakan_niaga <- !is.na(q3_data$state) & q3_data$state == "Rakan Niaga"
q3_data$state_needs_review <- !q3_known_state
q3_data$colour <- tolower(trimws(gsub("[[:space:]]+", " ", q3_data$colour)))
q3_data$colour[!is.na(q3_data$colour) & q3_data$colour == ""] <- NA_character_

# Exclude Rakan Niaga and rows without a usable region or colour.
q3_cars <- q3_data[
  !q3_data$is_rakan_niaga & !is.na(q3_data$region) & !is.na(q3_data$colour),
]

# Review excluded records, unmapped states and missing colours.
cat("Rakan Niaga rows excluded:", sum(q3_data$is_rakan_niaga), "\n")
cat("Unmapped states:", sum(!q3_data$is_rakan_niaga & is.na(q3_data$region)), "\n")
cat("Missing colours:", sum(!q3_data$is_rakan_niaga & is.na(q3_data$colour)), "\n")

# Count registrations by region and colour.
reg_col_counts <- table(q3_cars$region, q3_cars$colour)
print(reg_col_counts)
region_totals <- rowSums(reg_col_counts)
print(region_totals)
reg_col_pct <- round((reg_col_counts / region_totals) * 100, 5)
print(reg_col_pct)

# Check whether regions have tied favourite colours.
q3_tie_counts <- apply(reg_col_counts, 1, function(x) sum(x == max(x)))
print(q3_tie_counts)

# Colour mapping so each bar matches the vehicle colour label.
colour_palette <- c(
  white = "grey96", black = "grey15", grey = "grey50", silver = "grey80",
  red = "firebrick3", blue = "steelblue3", brown = "sienna4", green = "forestgreen",
  orange = "darkorange2", yellow = "gold2", gold = "goldenrod3", purple = "mediumpurple3",
  maroon = "darkred", beige = "bisque2", pink = "hotpink2", titanium = "slategray4"
)
q3_unmapped_colours <- setdiff(colnames(reg_col_pct), names(colour_palette))
if (length(q3_unmapped_colours) > 0) {
  stop("Add colours to colour_palette: ", paste(q3_unmapped_colours, collapse = ", "))
}

# Print each region's favourite colour, share and registration count.
favourite <- function(row_name, full_name) {
  x <- reg_col_pct[row_name, ]
  top <- which(x == max(x))
  cat("The favourite colour in the ", full_name, " is ",
      paste(names(x)[top], collapse = " and "), " (", round(x[top[1]], 2),
      "%, ", paste(reg_col_counts[row_name, top], collapse = " and "),
      " of ", region_totals[row_name], " vehicles)\n", sep = "")
}
favourite("Northern", "Northern region of Peninsular Malaysia")
favourite("Central", "Central region of Peninsular Malaysia")
favourite("East coast", "East Coast region of Peninsular Malaysia")
favourite("Southern", "Southern region of Peninsular Malaysia")
favourite("East Malaysia", "East Malaysia region (Sarawak, Sabah and Labuan)")

# Use a shared y-axis so the regional charts can be compared fairly.
y_max <- ceiling(max(reg_col_pct) / 10) * 10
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
              main = "3c. Vehicle Colour Distribution: East Coast (2019-2026)",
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
# Run through Q4(a) to inspect the existing CSV; sourcing the whole script reruns Section 0.
# Fuel-label handling belongs here and never changes shared cars.
q4_file <- file.path("outputs", "cars_clean.csv")
if (!file.exists(q4_file)) stop("Q4 requires the existing outputs/cars_clean.csv.")
# Read only the shared year and untouched source fuel label; no new package is needed.
q4_columns <- names(read.csv(q4_file, nrows = 0, check.names = FALSE))
stopifnot(all(c("year", "fuel_raw") %in% q4_columns))
q4_classes <- ifelse(q4_columns == "year", "integer",
                     ifelse(q4_columns == "fuel_raw", "character", "NULL"))
q4_data <- read.csv(q4_file, colClasses = q4_classes, na.strings = "")
stopifnot(nrow(q4_data) > 0, !anyNA(q4_data$year), all(q4_data$year %in% 2019:2026))
if (exists("q4_mapping", inherits = FALSE)) rm(q4_mapping)

# Q4(a): Start again here.
# First inventory each original label, then apply the agreed analysis grouping.
q4_label_counts <- as.data.frame(table(q4_data$fuel_raw, useNA = "ifany"),
                                 stringsAsFactors = FALSE)
names(q4_label_counts) <- c("fuel_label", "registrations")
q4_label_counts$fuel_label <- as.character(q4_label_counts$fuel_label)
q4_label_counts <- q4_label_counts[order(q4_label_counts$fuel_label), ]
q4a_mapping <- data.frame(
  fuel_label = c("diesel", "diesel_ng", "electric", "greendiesel", "greendiesel_ng",
                 "hybrid_diesel", "hybrid_petrol", "hydrogen", "other", "petrol",
                 "petrol_lng", "petrol_ng"),
  fuel_group = c("Diesel", "Diesel", "Electric", "Green diesel", "Green diesel",
                 "Diesel hybrid", "Petrol hybrid", "Hydrogen", "Unclassified",
                 "Petrol only", "Petrol + gas", "Petrol + gas"),
  stringsAsFactors = FALSE
)
if (anyNA(q4_label_counts$fuel_label)) {
  q4a_mapping <- rbind(q4a_mapping, data.frame(
    fuel_label = NA_character_, fuel_group = "Unclassified",
    stringsAsFactors = FALSE
  ))
}
if (!setequal(q4_label_counts$fuel_label, q4a_mapping$fuel_label)) {
  stop("Update the Q4(a) mapping to cover exactly the labels printed from this dataset.")
}
q4a_match <- match(q4_label_counts$fuel_label, q4a_mapping$fuel_label)
q4_label_counts$fuel_group <- q4a_mapping$fuel_group[q4a_match]
q4a_group_counts <- aggregate(registrations ~ fuel_group, q4_label_counts, sum)

cat("Number of unique raw fuel labels:", nrow(q4_label_counts), "\n\n")
cat("Raw labels and their registration counts:\n")
print(q4_label_counts[c("fuel_label", "registrations")], row.names = FALSE)
cat("\nGrouped totals across the eight supplied years:\n")
print(q4a_group_counts, row.names = FALSE)
cat("\nQ4(a) label-to-group decisions:\n")
print(q4_label_counts[c("fuel_label", "fuel_group")], row.names = FALSE)






# Q4(b): Annual counts and shares by the Q4(a) groups.
q4a_row_match <- match(q4_data$fuel_raw, q4a_mapping$fuel_label)
if (anyNA(q4a_row_match)) stop("Q4(a) mapping does not cover every fuel label in the data.")
q4_data$fuel_group <- q4a_mapping$fuel_group[q4a_row_match]
q4_years <- 2019:2026
q4_groups <- unique(q4a_mapping$fuel_group)
q4_counts <- table(factor(q4_data$year, levels = q4_years),
                   factor(q4_data$fuel_group, levels = q4_groups))
q4_totals <- rowSums(q4_counts)
q4_percent <- sweep(q4_counts, 1, q4_totals, "/") * 100
q4_annual <- as.data.frame(q4_counts, stringsAsFactors = FALSE)
names(q4_annual) <- c("year", "fuel_group", "registrations")
q4_annual$total_registrations <- rep(as.numeric(q4_totals), times = ncol(q4_counts))
q4_annual$percentage <- as.vector(q4_percent)
write.csv(q4_annual, "outputs/q4_annual_fuel.csv", row.names = FALSE)

# Plot larger and smaller groups in separate panels so the smaller trends remain visible.
q4_main <- c("Petrol only", "Green diesel", "Electric", "Petrol hybrid", "Diesel")
q4_rare <- setdiff(q4_groups, q4_main)
q4_colours <- setNames(c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7",
                         "#56B4E9", "#999999", "#000000", "#F0E442"), q4_groups)
q4_plot <- function(values, filename, title, percentage = FALSE) {
  png(filename, width = 1800, height = 1400, res = 150)
  on.exit(dev.off())
  par(mfrow = c(2, 1), mar = c(5, 7, 3, 10), oma = c(3, 0, 3, 0))
  for (groups in list(q4_main, q4_rare)) {
    panel_values <- values[, groups, drop = FALSE]
    matplot(q4_years, panel_values, type = "o", lty = 1,
            pch = seq_along(groups) + 14,
            col = q4_colours[groups], lwd = 2, cex = 0.8, xaxt = "n", yaxt = "n",
            ylim = c(0, max(panel_values) * 1.18 + .Machine$double.eps),
            xlab = "", ylab = "",
            main = if (identical(groups, q4_main)) "Larger registration groups" else "Smaller groups (separate y-axis scale)")
    axis(1, at = q4_years, labels = c(2019:2025, "2026*"))
    q4_ticks <- axTicks(2)
    q4_tick_labels <- if (percentage) format(q4_ticks, scientific = FALSE, trim = TRUE, digits = 3) else
      format(round(q4_ticks), big.mark = ",", scientific = FALSE, trim = TRUE)
    axis(2, at = q4_ticks, labels = q4_tick_labels, las = 1)
    mtext("Registration year", side = 1, line = 3, cex = 0.85)
    mtext(if (percentage) "Share of all registrations (%)" else "Registrations (vehicles)",
          side = 2, line = 5, cex = 0.85)
    legend("topright", inset = c(-0.15, 0), xpd = NA,
           legend = groups, col = q4_colours[groups], lty = 1,
           pch = seq_along(groups) + 14, lwd = 2, bty = "n", cex = 0.85, ncol = 1)
  }
  mtext(title, outer = TRUE, side = 3, line = 1, font = 2, cex = 1.2)
  mtext("*2026: January-October only; 2019-2025: full years. Source: supplied eLearn data.",
        outer = TRUE, side = 1, line = 1, cex = 0.8)
  mtext("Percent denominator: all registrations in each year, including Unclassified.",
        outer = TRUE, side = 1, line = 2, cex = 0.8)
}
q4_plot(q4_counts, "outputs/q4_fuel_counts.png", "Annual registration counts by fuel group, 2019-2026")
q4_plot(q4_percent, "outputs/q4_fuel_percentages.png", "Annual registration shares by fuel group, 2019-2026", TRUE)
q4_baseline <- read.csv("outputs/cleaning_summary.csv")
stopifnot(sum(q4_counts) == nrow(q4_data),
          all(q4_totals == q4_baseline$retained[match(q4_years, q4_baseline$source_year)]),
          all(abs(rowSums(q4_percent) - 100) < 1e-8),
          sum(q4_annual$registrations) == nrow(q4_data))
message("Q4(b) checks passed: annual counts and percentages reconcile to all registrations.")

# Q4(c): Interpret the count and percentage charts and give inventory advice.
# TODO: Compare counts and shares, including the difference between market size and mix.
# TODO: Discuss 2026 as a partial year and use the percentage chart for mix comparison.
# TODO: Justify a dealership inventory recommendation from these results.

# 5. Brand country of origin (owner: __________) ----------------------------
# Input: cars$maker. Create an explicit maker-to-origin_country lookup.
# TODO: Justify at least TWO ambiguous/cross-owned brands and rare/unlisted makers.
# TODO: Join mapping without duplicating/dropping transactions; review unmapped makers.
# TODO: Plot annual shares of TOTAL registrations by origin_country, 2019–2026.
# TODO: Calculate 2026 minus 2019 share in percentage points; identify the
#       largest gain and steepest decline using numerical evidence.
# TODO: Cite mapping sources in this script and in the report.
