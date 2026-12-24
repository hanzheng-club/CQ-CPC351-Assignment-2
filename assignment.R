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

# 1. Registrations by state JPJ office ---------------------------------------
# Run Section 1 after Section 0 using in-memory cars, or standalone from
# outputs/cars_clean.csv. All state-label normalisation stays local to Q1.
if (exists("cars", inherits = FALSE) && is.data.frame(cars) &&
    all(c("year", "state_raw") %in% names(cars))) {
  q1_data <- cars[, c("year", "state_raw"), drop = FALSE]
} else {
  q1_file <- file.path("outputs", "cars_clean.csv")
  if (!file.exists(q1_file)) stop("Q1 requires in-memory cars or outputs/cars_clean.csv.")
  q1_columns <- names(read.csv(q1_file, nrows = 0, check.names = FALSE))
  stopifnot(all(c("year", "state_raw") %in% q1_columns))
  q1_classes <- ifelse(q1_columns == "year", "integer",
                       ifelse(q1_columns == "state_raw", "character", "NULL"))
  q1_data <- read.csv(q1_file, colClasses = q1_classes, na.strings = NULL,
                      check.names = FALSE, strip.white = FALSE)
}
q1_n_rows <- nrow(q1_data)
stopifnot(q1_n_rows > 0, !anyNA(q1_data$year))

# Canonicalise office labels (16 state/federal territory JPJ offices + Rakan Niaga).
# Normalise each unique label once and map back for speed on 5.7M rows, stripping
# the "W.P. " prefix so federal territories use concise, consistent names.
q1_offices <- c("Johor", "Kedah", "Kelantan", "Melaka", "Negeri Sembilan",
                "Pahang", "Perak", "Perlis", "Pulau Pinang", "Sabah", "Sarawak",
                "Selangor", "Terengganu", "Kuala Lumpur", "Labuan", "Putrajaya",
                "Rakan Niaga")
q1_raw_unique <- unique(q1_data$state_raw)
q1_clean_unique <- trimws(gsub("[[:space:]]+", " ", q1_raw_unique))
q1_clean_unique[!is.na(q1_clean_unique) & q1_clean_unique == ""] <- NA_character_
q1_clean_unique <- sub("^W\\.P\\. +", "", q1_clean_unique, ignore.case = TRUE)
q1_match_unique <- match(tolower(q1_clean_unique), tolower(q1_offices))
q1_known_unique <- !is.na(q1_match_unique)
q1_clean_unique[q1_known_unique] <- q1_offices[q1_match_unique[q1_known_unique]]

q1_idx <- match(q1_data$state_raw, q1_raw_unique)
q1_data$state <- q1_clean_unique[q1_idx]
q1_data$state_needs_review <- !q1_known_unique[q1_idx]

# Review unknown or missing office labels before counting.
q1_unknown_count <- sum(q1_data$state_needs_review)
cat("\nQ1 unknown/missing state labels:", q1_unknown_count, "\n")
if (q1_unknown_count > 0) {
  print(table(q1_data$state_raw[q1_data$state_needs_review], useNA = "ifany"))
  stop("Q1 found unexpected state labels; review q1_offices before counting.")
}

# Count registrations by JPJ office (including Rakan Niaga) and year (2019-2026).
q1_years <- 2019:2026
stopifnot(setequal(sort(unique(q1_data$year)), q1_years))
q1_counts <- table(
  factor(q1_data$state, levels = q1_offices),
  factor(q1_data$year, levels = q1_years)
)
q1_office_totals <- rowSums(q1_counts)
q1_order <- order(-q1_office_totals, rownames(q1_counts))
q1_counts <- q1_counts[q1_order, , drop = FALSE]
q1_office_totals <- q1_office_totals[q1_order]
q1_year_totals <- colSums(q1_counts)
q1_annual_pct <- sweep(q1_counts, 2, q1_year_totals, "/") * 100

# Export tidy long and wide summary tables to outputs/.
q1_long <- as.data.frame(q1_counts, stringsAsFactors = FALSE)
names(q1_long) <- c("state", "year", "registrations")
q1_long$year <- as.integer(q1_long$year)
q1_long$annual_total <- rep(as.numeric(q1_year_totals), each = nrow(q1_counts))
q1_long$annual_share_pct <- as.vector(q1_annual_pct)

q1_wide <- data.frame(
  state = rownames(q1_counts),
  as.data.frame.matrix(q1_counts, check.names = FALSE),
  total_2019_2026 = as.integer(q1_office_totals),
  overall_share_pct = round(as.numeric(q1_office_totals) / sum(q1_office_totals) * 100, 4),
  row.names = NULL,
  check.names = FALSE,
  stringsAsFactors = FALSE
)
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
write.csv(q1_long, file.path("outputs", "q1_office_registrations_long.csv"), row.names = FALSE)
write.csv(q1_wide, file.path("outputs", "q1_office_registrations_wide.csv"), row.names = FALSE)

cat("\nQ1 annual registrations by state JPJ office (including Rakan Niaga):\n")
print(q1_wide, row.names = FALSE)

# Visual 1a: Annotated heatmap showing exact counts for all 17 offices across 2019-2026.
# Log10 colour shading keeps both Rakan Niaga (hundreds of thousands) and smaller
# state offices (hundreds or zero) clearly distinguishable in one compact A4 figure.
q1_plot_heatmap <- function(counts_mat, totals_vec, filename) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 5.0, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  layout(matrix(c(1, 2), nrow = 1), widths = c(5.65, 0.85))
  par(cex = 1, mgp = c(1.9, 0.3, 0), tcl = -0.25)

  n_row <- nrow(counts_mat)
  n_col <- ncol(counts_mat)
  log_vals <- log10(counts_mat + 1)
  max_log <- max(log_vals)
  pal <- colorRampPalette(c("#F7FBFF", "#DEEBF7", "#9ECAE1", "#4292C6", "#2171B5", "#08306B"))(256)

  # Main heatmap panel (extra right margin holds the 8-year total column).
  par(mar = c(2.6, 6.2, 1.6, 4.4), oma = c(1.4, 0, 2.6, 0))
  image(
    x = seq_len(n_col), y = seq_len(n_row),
    z = t(log_vals[n_row:1, , drop = FALSE]),
    col = pal, zlim = c(0, max_log),
    axes = FALSE, xlab = "", ylab = ""
  )
  box(col = "grey55")
  abline(v = seq(0.5, n_col + 0.5, by = 1), col = "white", lwd = 1.1)
  abline(h = seq(0.5, n_row + 0.5, by = 1), col = "white", lwd = 1.1)

  # Print exact counts inside every cell; switch to white text only on dark-blue cells.
  for (i in seq_len(n_row)) {
    y_pos <- n_row - i + 1
    for (j in seq_len(n_col)) {
      val <- counts_mat[i, j]
      txt_col <- if (log_vals[i, j] >= max_log * 0.70) "white" else "#111111"
      text(j, y_pos, labels = format(val, big.mark = ",", trim = TRUE),
           col = txt_col, cex = 0.72, font = if (i == 1) 2 else 1)
    }
  }

  axis(1, at = seq_len(n_col), labels = c(2019:2025, "2026*"), tick = FALSE, cex.axis = 0.8)
  axis(2, at = seq_len(n_row), labels = rev(rownames(counts_mat)),
       las = 1, tick = FALSE, cex.axis = 0.8)
  mtext("Registration year", side = 1, line = 1.5, cex = 0.8)
  mtext("Vehicle Registrations by State JPJ Office (Including Rakan Niaga), 2019-2026",
        outer = TRUE, side = 3, line = 1.4, font = 2, cex = 1.05)
  mtext("Exact annual counts (vehicles), ordered by 2019-2026 total; shading uses log10(count + 1) scale",
        outer = TRUE, side = 3, line = 0.4, cex = 0.75, col = "grey30")

  # Place 8-year totals cleanly beside each office row.
  usr <- par("usr")
  total_x <- usr[2] + (usr[2] - usr[1]) * 0.085
  text(total_x, n_row + 1, labels = "8-yr Total", xpd = NA, font = 2, cex = 0.75)
  for (i in seq_len(n_row)) {
    y_pos <- n_row - i + 1
    text(total_x, y_pos,
         labels = format(totals_vec[i], big.mark = ",", trim = TRUE),
         xpd = NA, cex = 0.72, font = if (i == 1) 2 else 1, col = "#222222")
  }

  # Right-hand colourbar legend on the log10 count scale.
  par(mar = c(2.6, 0.2, 1.6, 3.6))
  scale_seq <- seq(0, max_log, length.out = 256)
  image(x = 1, y = scale_seq, z = matrix(scale_seq, nrow = 1),
        col = pal, axes = FALSE, xlab = "", ylab = "")
  box(col = "grey55")
  tick_counts <- c(0, 10, 100, 1000, 10000, 100000, 500000)
  tick_pos <- log10(tick_counts + 1)
  keep <- tick_pos <= max_log
  axis(4, at = tick_pos[keep],
       labels = format(tick_counts[keep], big.mark = ",", scientific = FALSE, trim = TRUE),
       las = 1, cex.axis = 0.72, mgp = c(1.9, 0.5, 0))
  mtext("Vehicles\n(log scale)", side = 3, line = 0.2, at = 1.6, cex = 0.70)

  total_str <- format(sum(counts_mat), big.mark = ",", trim = TRUE)
  mtext(paste0("*2026 covers January-October only; 2019-2025 are full calendar years. ",
               "Source: JPJ via data.gov.my (eLearn@USM snapshot; n = ", total_str, ")."),
        outer = TRUE, side = 1, line = 0.2, cex = 0.70)
}
q1_plot_heatmap(q1_counts, q1_office_totals,
                file.path("outputs", "q1_office_registrations_heatmap.png"))

# Visual 1b: Compact 2-panel annual trend chart separating Rakan Niaga from leading
# state JPJ offices (all 17 offices' exact annual counts appear in the heatmap above).
q1_plot_trends <- function(counts_mat, years_vec, filename) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 4.8, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  par(mfrow = c(2, 1), oma = c(2.4, 0, 1.8, 0))
  par(cex = 1, mar = c(2.9, 4.6, 1.6, 8.9), mgp = c(1.9, 0.5, 0), tcl = -0.25)

  state_names <- setdiff(rownames(counts_mat), "Rakan Niaga")
  rn_share <- sum(counts_mat["Rakan Niaga", ]) / sum(counts_mat) * 100
  panel_a_mat <- rbind(
    "Rakan Niaga" = counts_mat["Rakan Niaga", ],
    "All 16 State Offices" = colSums(counts_mat[state_names, , drop = FALSE])
  )
  top6_states <- state_names[seq_len(min(6, length(state_names)))]

  panels <- list(
    list(mat = panel_a_mat,
         title = paste0("Panel A: Rakan Niaga (",
                        formatC(rn_share, format = "f", digits = 1),
                        "% of total) vs. All 16 State JPJ Offices Combined"),
         cols = c("#0072B2", "#D55E00"), lty = c(1, 2), pch = c(16, 17)),
    list(mat = counts_mat[top6_states, , drop = FALSE],
         title = "Panel B: Top 6 State JPJ Offices by 2019-2026 Total Registrations",
         cols = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"),
         lty = c(1, 2, 1, 4, 2, 5), pch = c(16, 17, 15, 18, 1, 2))
  )

  for (p in panels) {
    vals <- t(p$mat)
    labels <- rownames(p$mat)
    y_upper <- max(vals) * 1.18 + .Machine$double.eps
    matplot(years_vec, vals, type = "o", lty = p$lty, pch = p$pch, col = p$cols,
            lwd = 1.8, cex = 0.75, xaxt = "n", yaxt = "n",
            ylim = c(0, y_upper), xlab = "", ylab = "",
            panel.first = grid(nx = NA, ny = NULL, col = "grey88", lty = "dotted"))
    title(main = p$title, line = 0.5, cex.main = 0.85)
    axis(1, at = years_vec, labels = c(2019:2025, "2026*"), cex.axis = 0.8)
    ticks <- axTicks(2)
    axis(2, at = ticks,
         labels = format(round(ticks), big.mark = ",", scientific = FALSE, trim = TRUE),
         las = 1, cex.axis = 0.8)
    mtext("Registration year", side = 1, line = 1.6, cex = 0.8)
    mtext("Registrations (vehicles)", side = 2, line = 3.5, cex = 0.8)
    usr <- par("usr")
    legend(x = usr[2] + (usr[2] - usr[1]) * 0.025, y = usr[4],
           xjust = 0, yjust = 1, xpd = NA,
           legend = labels, col = p$cols, lty = p$lty, pch = p$pch,
           lwd = 1.8, bty = "n", cex = 0.8, y.intersp = 1.2)
  }

  mtext("Annual Vehicle Registration Trends by JPJ Channel and Leading State Offices, 2019-2026",
        outer = TRUE, side = 3, line = 0.5, font = 2, cex = 1.05)
  mtext("*2026 covers January-October only; 2019-2025 are full calendar years. Source: JPJ via data.gov.my (eLearn@USM snapshot).",
        outer = TRUE, side = 1, line = 0.3, cex = 0.70)
  mtext("Separate y-axis scales per panel. The other 10 state offices are shown in Figure 1.1.",
        outer = TRUE, side = 1, line = 1.3, cex = 0.70)
}
q1_plot_trends(q1_counts, q1_years,
               file.path("outputs", "q1_office_registrations_trends.png"))

# Q1 integrity assertions.
stopifnot(sum(q1_counts) == q1_n_rows,
          sum(q1_long$registrations) == q1_n_rows,
          sum(q1_wide$total_2019_2026) == q1_n_rows,
          nrow(q1_counts) == length(q1_offices),
          all(abs(colSums(q1_annual_pct) - 100) < 1e-8))
if (file.exists(file.path("outputs", "cleaning_summary.csv"))) {
  q1_baseline <- read.csv(file.path("outputs", "cleaning_summary.csv"))
  stopifnot(all(q1_year_totals == q1_baseline$retained[match(q1_years, q1_baseline$source_year)]))
}
message("Q1 checks passed: all 17 offices (including Rakan Niaga) reconcile across 2019-2026.")

# 2. Top five brands in Pulau Pinang -----------------------------------------
# Run Section 2 after Section 0 using in-memory cars, or standalone from
# outputs/cars_clean.csv. Maker and state cleanup stay local to Q2.
if (exists("cars", inherits = FALSE) && is.data.frame(cars) &&
    all(c("year", "state_raw", "maker_raw") %in% names(cars))) {
  q2_data <- cars[, c("year", "state_raw", "maker_raw"), drop = FALSE]
} else {
  q2_file <- file.path("outputs", "cars_clean.csv")
  if (!file.exists(q2_file)) stop("Q2 requires in-memory cars or outputs/cars_clean.csv.")
  q2_columns <- names(read.csv(q2_file, nrows = 0, check.names = FALSE))
  stopifnot(all(c("year", "state_raw", "maker_raw") %in% q2_columns))
  q2_classes <- ifelse(q2_columns == "year", "integer",
                       ifelse(q2_columns %in% c("state_raw", "maker_raw"), "character", "NULL"))
  q2_data <- read.csv(q2_file, colClasses = q2_classes, na.strings = NULL,
                      check.names = FALSE, strip.white = FALSE)
}
stopifnot(nrow(q2_data) > 0, !anyNA(q2_data$year))

# Normalise state labels on unique values for speed, then filter strictly to the
# Pulau Pinang state JPJ office (excluding Rakan Niaga) for 2019-2021.
q2_state_unique <- unique(q2_data$state_raw)
q2_state_norm <- trimws(gsub("[[:space:]]+", " ", q2_state_unique))
q2_state_norm[!is.na(q2_state_norm) & q2_state_norm == ""] <- NA_character_
q2_state_clean <- q2_state_norm[match(q2_data$state_raw, q2_state_unique)]

q2_years <- 2019:2021
q2_pp <- q2_data[
  !is.na(q2_state_clean) & tolower(q2_state_clean) == "pulau pinang" &
    q2_data$year %in% q2_years,
  , drop = FALSE
]
stopifnot(nrow(q2_pp) > 0)

# Normalise maker labels (collapse whitespace, convert blanks to NA, uppercase).
q2_pp$maker <- trimws(gsub("[[:space:]]+", " ", q2_pp$maker_raw))
q2_pp$maker[!is.na(q2_pp$maker) & q2_pp$maker == ""] <- NA_character_
q2_pp$maker <- toupper(q2_pp$maker)

# Missing-maker policy: document missing count and exclude missing makers from brand
# ranking while retaining all Pulau Pinang registrations in the annual denominator.
q2_missing_makers <- sum(is.na(q2_pp$maker))
cat("\nQ2 Pulau Pinang (2019-2021) total registrations:", nrow(q2_pp), "\n")
cat("Q2 missing maker labels:", q2_missing_makers, "\n")

# Tie policy: select top 5 brands per year; if a tie occurs at 5th place, retain
# all brands tied at the 5th-place count and flag tie_at_fifth = TRUE.
q2_top5_list <- lapply(q2_years, function(yr) {
  yr_rows <- q2_pp[q2_pp$year == yr, , drop = FALSE]
  yr_total <- nrow(yr_rows)
  counts <- table(yr_rows$maker[!is.na(yr_rows$maker)])
  # Order descending by count, breaking any ties alphabetically for determinism.
  counts <- counts[order(-as.integer(counts), names(counts))]
  stopifnot(length(counts) >= 5L)
  fifth_count <- as.integer(counts[5])
  has_tie_at_fifth <- length(counts) > 5L && as.integer(counts[6]) == fifth_count
  selected <- counts[as.integer(counts) >= fifth_count]

  data.frame(
    year = yr,
    rank = rank(-as.integer(selected), ties.method = "min"),
    maker = names(selected),
    registrations = as.integer(selected),
    year_total_registrations = yr_total,
    year_share_pct = as.integer(selected) / yr_total * 100,
    tie_at_fifth = has_tie_at_fifth,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
})
q2_top5 <- do.call(rbind, q2_top5_list)
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
write.csv(q2_top5, file.path("outputs", "q2_pulau_pinang_top5_brands.csv"), row.names = FALSE)

cat("\nQ2 Top 5 registered vehicle brands in Pulau Pinang (2019-2021):\n")
print(q2_top5, row.names = FALSE)
cat("Ties at 5th place:", any(q2_top5$tie_at_fifth), "\n")

# Rakan Niaga channel share by brand (nationwide, 2019-2021). This supports the
# report's explanation of why high-volume brands can rank low at a state office.
q2_national <- q2_data[q2_data$year %in% q2_years, , drop = FALSE]
q2_nat_maker <- toupper(trimws(gsub("[[:space:]]+", " ", q2_national$maker_raw)))
q2_nat_state <- tolower(trimws(gsub("[[:space:]]+", " ", q2_national$state_raw)))
q2_channel <- do.call(rbind, lapply(unique(q2_top5$maker), function(brand) {
  is_brand <- !is.na(q2_nat_maker) & q2_nat_maker == brand
  via_rn <- sum(is_brand & !is.na(q2_nat_state) & q2_nat_state == "rakan niaga")
  data.frame(maker = brand, national_registrations = sum(is_brand),
             via_rakan_niaga = via_rn,
             rakan_niaga_pct = round(via_rn / sum(is_brand) * 100, 1),
             stringsAsFactors = FALSE)
}))
cat("\nQ2 share of each leading brand registered through Rakan Niaga (nationwide, 2019-2021):\n")
print(q2_channel, row.names = FALSE)

# Visual 2: Three-panel horizontal bar chart comparing each year's top 5 brands
# on a shared, vertically aligned x-axis scale with consistent brand colours and a dedicated legend row.
q2_plot_top5 <- function(top5_df, years_vec, missing_count, filename) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 5.4, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  layout(matrix(1:4, ncol = 1), heights = c(1, 1, 1, 0.32))
  par(cex = 1, oma = c(2.4, 0, 2.6, 0), mgp = c(1.9, 0.4, 0), tcl = -0.25)

  # Assign a consistent colourblind-safe colour to every brand appearing in any year's top 5.
  all_brands <- names(sort(tapply(top5_df$registrations, top5_df$maker, sum), decreasing = TRUE))
  base_cols <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#882255", "#44AA99")
  brand_cols <- setNames(rep(base_cols, length.out = length(all_brands)), all_brands)
  pretty_name <- function(x) {
    ifelse(x == "BMW", "BMW", tools::toTitleCase(tolower(x)))
  }

  x_max <- ceiling(max(top5_df$registrations) * 1.15 / 200) * 200
  par(mar = c(2.7, 6.2, 1.5, 1.6))
  for (yr in years_vec) {
    sub_df <- top5_df[top5_df$year == yr, , drop = FALSE]
    # Reverse order so rank #1 sits at the top of the horizontal bar chart.
    sub_rev <- sub_df[nrow(sub_df):1, , drop = FALSE]
    yr_total <- sub_df$year_total_registrations[1]

    bp <- barplot(
      sub_rev$registrations,
      horiz = TRUE,
      names.arg = pretty_name(sub_rev$maker),
      las = 1,
      col = brand_cols[sub_rev$maker],
      border = NA,
      xlim = c(0, x_max),
      xaxt = "n",
      xlab = "",
      cex.names = 0.8
    )
    title(main = paste0(yr, " (Total: ", format(yr_total, big.mark = ","), ")"),
          line = 0.4, cex.main = 0.9)
    abline(v = axTicks(1), col = "grey88", lty = "dotted")
    # Redraw bars over the vertical gridlines for crisp edges.
    barplot(
      sub_rev$registrations,
      horiz = TRUE,
      add = TRUE,
      axes = FALSE,
      col = brand_cols[sub_rev$maker],
      border = NA
    )
    ticks <- axTicks(1)
    axis(1, at = ticks, labels = format(ticks, big.mark = ",", trim = TRUE), cex.axis = 0.8)
    mtext("Registered vehicles", side = 1, line = 1.5, cex = 0.8)

    bar_labels <- paste0(
      format(sub_rev$registrations, big.mark = ",", trim = TRUE),
      " (", formatC(sub_rev$year_share_pct, format = "f", digits = 1), "%)"
    )
    text(x = sub_rev$registrations + x_max * 0.01, y = bp,
         labels = bar_labels, adj = 0, cex = 0.8, col = "#1A1A1A")
  }

  # Dedicated bottom panel for the shared brand colour legend.
  par(mar = c(0, 0, 0, 0))
  plot.new()
  legend("center", ncol = 4, bty = "n",
         legend = pretty_name(all_brands), fill = brand_cols[all_brands],
         border = NA, cex = 0.8, x.intersp = 0.5)

  mtext("Top Five Registered Vehicle Brands in Pulau Pinang JPJ Office, 2019-2021",
        outer = TRUE, side = 3, line = 1.4, font = 2, cex = 1.05)
  mtext("Ranked separately for each year on a shared horizontal scale; percentages show share of Pulau Pinang annual total",
        outer = TRUE, side = 3, line = 0.4, cex = 0.75, col = "grey30")
  mtext(paste0("Scope: Pulau Pinang state JPJ office only (Rakan Niaga excluded). Missing makers: ",
               missing_count, "; ties at 5th place: ",
               if (any(top5_df$tie_at_fifth)) "Yes" else "None",
               "."),
        outer = TRUE, side = 1, line = 0.3, cex = 0.70)
  mtext("2019-2021 are full calendar years. Source: JPJ via data.gov.my (eLearn@USM snapshot).",
        outer = TRUE, side = 1, line = 1.3, cex = 0.70)
}
q2_plot_top5(q2_top5, q2_years, q2_missing_makers,
             file.path("outputs", "q2_pulau_pinang_top5_brands.png"))

# Q2 integrity assertions.
q2_year_totals <- tapply(q2_pp$year, q2_pp$year, length)
stopifnot(nrow(q2_pp) == sum(q2_year_totals),
          all(q2_years %in% unique(q2_top5$year)),
          all(q2_top5$registrations > 0),
          all(q2_top5$year_share_pct > 0 & q2_top5$year_share_pct <= 100),
          all(q2_top5$year_total_registrations == as.integer(q2_year_totals[as.character(q2_top5$year)])))
if (exists("q1_counts", inherits = FALSE)) {
  stopifnot(all(as.integer(q2_year_totals[as.character(q2_years)]) ==
                  as.integer(q1_counts["Pulau Pinang", as.character(q2_years)])))
}
message("Q2 checks passed: top five Pulau Pinang brands verified for 2019, 2020, and 2021.")

# 3. Favourite colour by region ----------------------------------------------
# Run Section 3 after Section 0 using in-memory cars, or standalone from
# outputs/cars_clean.csv. State and colour cleanup stay local to Q3.
if (exists("cars", inherits = FALSE) && is.data.frame(cars) &&
    all(c("state_raw", "colour_raw") %in% names(cars))) {
  q3_data <- cars[, c("state_raw", "colour_raw"), drop = FALSE]
} else {
  q3_file <- file.path("outputs", "cars_clean.csv")
  if (!file.exists(q3_file)) stop("Q3 requires in-memory cars or outputs/cars_clean.csv.")
  q3_columns <- names(read.csv(q3_file, nrows = 0, check.names = FALSE))
  stopifnot(all(c("state_raw", "colour_raw") %in% q3_columns))
  q3_classes <- ifelse(q3_columns %in% c("state_raw", "colour_raw"), "character", "NULL")
  q3_data <- read.csv(q3_file, colClasses = q3_classes, na.strings = NULL,
                      check.names = FALSE, strip.white = FALSE)
}
q3_n_rows <- nrow(q3_data)
stopifnot(q3_n_rows > 0)

# Map the 16 state/federal territory JPJ offices to the five required regions.
q3_regions <- c("Northern", "Central", "East coast", "Southern", "East Malaysia")
q3_region_lookup <- c(
  "Perlis" = "Northern", "Kedah" = "Northern", "Pulau Pinang" = "Northern",
  "Perak" = "Northern", "Selangor" = "Central", "Kuala Lumpur" = "Central",
  "Putrajaya" = "Central", "Negeri Sembilan" = "Central",
  "Pahang" = "East coast", "Terengganu" = "East coast", "Kelantan" = "East coast",
  "Melaka" = "Southern", "Johor" = "Southern", "Sarawak" = "East Malaysia",
  "Sabah" = "East Malaysia", "Labuan" = "East Malaysia"
)
q3_state_labels <- c(names(q3_region_lookup), "Rakan Niaga")

# Normalize unique state and colour labels locally, then map back to all rows.
q3_state_unique <- unique(q3_data$state_raw)
q3_state_norm <- trimws(gsub("[[:space:]]+", " ", q3_state_unique))
q3_state_norm[!is.na(q3_state_norm) & q3_state_norm == ""] <- NA_character_
q3_state_norm <- sub("^W\\.P\\. +", "", q3_state_norm, ignore.case = TRUE)
q3_state_match <- match(tolower(q3_state_norm), tolower(q3_state_labels))
q3_known_state <- !is.na(q3_state_match)
q3_state_norm[q3_known_state] <- q3_state_labels[q3_state_match[q3_known_state]]

q3_state_idx <- match(q3_data$state_raw, q3_state_unique)
q3_data$state <- q3_state_norm[q3_state_idx]
q3_data$region <- unname(q3_region_lookup[q3_data$state])
q3_data$is_rakan_niaga <- !is.na(q3_data$state) & q3_data$state == "Rakan Niaga"
q3_data$state_needs_review <- !q3_known_state[q3_state_idx]

q3_colour_unique <- unique(q3_data$colour_raw)
q3_colour_norm <- tolower(trimws(gsub("[[:space:]]+", " ", q3_colour_unique)))
q3_colour_norm[!is.na(q3_colour_norm) & q3_colour_norm == ""] <- NA_character_
q3_data$colour <- q3_colour_norm[match(q3_data$colour_raw, q3_colour_unique)]

# Exclude Rakan Niaga and rows without a usable region or colour.
q3_cars <- q3_data[
  !q3_data$is_rakan_niaga & !is.na(q3_data$region) & !is.na(q3_data$colour),
  , drop = FALSE
]
q3_rakan_niaga_n <- sum(q3_data$is_rakan_niaga)
q3_unmapped_n <- sum(!q3_data$is_rakan_niaga & is.na(q3_data$region))
q3_missing_colour_n <- sum(!q3_data$is_rakan_niaga & !is.na(q3_data$region) & is.na(q3_data$colour))

# Review excluded records, unmapped states, and missing colours.
cat("\nQ3 Rakan Niaga rows excluded:", q3_rakan_niaga_n, "\n")
cat("Q3 unmapped non-Rakan-Niaga states:", q3_unmapped_n, "\n")
cat("Q3 missing colours (regional rows):", q3_missing_colour_n, "\n")
cat("Q3 retained regional registrations:", nrow(q3_cars), "\n")

# Count registrations by region and colour, and compute within-region shares (%).
q3_reg_col_counts <- table(
  factor(q3_cars$region, levels = q3_regions),
  q3_cars$colour
)
q3_region_totals <- rowSums(q3_reg_col_counts)
q3_reg_col_pct <- sweep(q3_reg_col_counts, 1, q3_region_totals, "/") * 100
q3_tie_counts <- apply(q3_reg_col_counts, 1, function(x) sum(x == max(x)))

cat("\nQ3 regional vehicle totals (2019-2026*, excluding Rakan Niaga):\n")
print(q3_region_totals)
cat("\nQ3 regional colour counts:\n")
print(q3_reg_col_counts)
cat("\nQ3 regional colour shares (%):\n")
print(round(q3_reg_col_pct, 5))
cat("\nQ3 number of colours tied for favourite per region:\n")
print(q3_tie_counts)

# Export regional colour counts and shares to outputs/.
q3_summary <- do.call(rbind, lapply(q3_regions, function(reg) {
  cnt <- as.integer(q3_reg_col_counts[reg, ])
  pct <- as.numeric(q3_reg_col_pct[reg, ])
  cols <- colnames(q3_reg_col_counts)
  ord <- order(-cnt, cols)
  cnt <- cnt[ord]
  pct <- pct[ord]
  cols <- cols[ord]
  top_cnt <- max(cnt)
  data.frame(
    region = reg,
    rank = rank(-cnt, ties.method = "min"),
    colour = cols,
    registrations = cnt,
    region_total = as.integer(q3_region_totals[reg]),
    share_pct = pct,
    is_favourite = cnt == top_cnt,
    tie_for_favourite = sum(cnt == top_cnt) > 1L,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}))
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
write.csv(q3_summary, file.path("outputs", "q3_regional_colour_summary.csv"),
          row.names = FALSE)

# Colour mapping so each bar matches the vehicle colour label.
q3_colour_palette <- c(
  white = "grey96", black = "grey15", grey = "grey50", silver = "grey80",
  red = "firebrick3", blue = "steelblue3", brown = "sienna4", green = "forestgreen",
  orange = "darkorange2", yellow = "gold2", gold = "goldenrod3", purple = "mediumpurple3",
  maroon = "darkred", beige = "bisque2", pink = "hotpink2", titanium = "slategray4"
)
q3_unmapped_colours <- setdiff(colnames(q3_reg_col_pct), names(q3_colour_palette))
if (length(q3_unmapped_colours) > 0) {
  stop("Add colours to q3_colour_palette: ", paste(q3_unmapped_colours, collapse = ", "))
}

# Print each region's favourite colour, share, and registration count.
q3_region_descriptions <- c(
  "Northern" = "Northern region of Peninsular Malaysia",
  "Central" = "Central region of Peninsular Malaysia",
  "East coast" = "East Coast region of Peninsular Malaysia",
  "Southern" = "Southern region of Peninsular Malaysia",
  "East Malaysia" = "East Malaysia region (Sarawak, Sabah and Labuan)"
)
q3_print_favourite <- function(row_name, full_name) {
  x <- q3_reg_col_pct[row_name, ]
  top <- which(q3_reg_col_counts[row_name, ] == max(q3_reg_col_counts[row_name, ]))
  cat("The favourite colour in the ", full_name, " is ",
      paste(names(x)[top], collapse = " and "), " (", round(x[top[1]], 2),
      "%, ", paste(format(q3_reg_col_counts[row_name, top], big.mark = ",", trim = TRUE),
                   collapse = " and "),
      " of ", format(q3_region_totals[row_name], big.mark = ",", trim = TRUE),
      " vehicles)\n", sep = "")
}
cat("\nQ3 favourite colour by region (2019-2026*, excluding Rakan Niaga):\n")
for (q3_reg in q3_regions) {
  q3_print_favourite(q3_reg, q3_region_descriptions[q3_reg])
}

# Visual 3: Compact six-panel figure (3a-3e regional distributions on a shared
# y-axis plus a summary table panel) saved directly to outputs/ without mutating
# global par() or emitting Rplots.pdf.
q3_plot_regions <- function(counts_mat, pct_mat, totals_vec, palette,
                            rakan_niaga_n, unmapped_n, missing_colour_n, filename) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 6.9, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  par(mfrow = c(3, 2), oma = c(2.6, 0, 2.6, 0))
  par(cex = 1, mar = c(4.6, 2.9, 1.5, 0.3), mgp = c(1.9, 0.45, 0), tcl = -0.25)

  y_max <- ceiling(max(pct_mat) / 10) * 10
  panel_meta <- list(
    list(key = "Northern", label = "3a. Northern Region"),
    list(key = "Central", label = "3b. Central Region"),
    list(key = "East coast", label = "3c. East Coast Region"),
    list(key = "Southern", label = "3d. Southern Region"),
    list(key = "East Malaysia", label = "3e. East Malaysia")
  )

  for (pm in panel_meta) {
    cnt_row <- counts_mat[pm$key, ]
    pct_row <- pct_mat[pm$key, ]
    ord <- order(-cnt_row, names(cnt_row))
    vals <- pct_row[ord]
    col_names <- names(vals)
    reg_total <- totals_vec[pm$key]

    panel_title <- paste0(pm$label, "  (n = ",
                          format(reg_total, big.mark = ",", trim = TRUE), ")")
    # Headroom above the tallest bar leaves space for its rotated value label.
    bp <- barplot(
      vals,
      names.arg = tools::toTitleCase(col_names),
      col = palette[col_names],
      border = "grey35",
      ylim = c(0, y_max * 1.08),
      yaxt = "n",
      las = 2,
      xlab = "",
      ylab = "Registered vehicles (%)",
      cex.names = 0.75,
      cex.lab = 0.75
    )
    axis(2, at = seq(0, y_max, by = 10), las = 1, cex.axis = 0.75)
    title(main = panel_title, line = 0.4, cex.main = 0.85)
    abline(h = seq(0, y_max, by = 10), col = "grey88", lty = "dotted")
    # Redraw bars cleanly above horizontal gridlines.
    barplot(
      vals,
      add = TRUE,
      axes = FALSE,
      axisnames = FALSE,
      col = palette[col_names],
      border = "grey35"
    )
    # Rotate value labels so all 16 stay readable without touching each other.
    lbls <- ifelse(vals > 0 & vals < 0.05, "<0.1",
                   formatC(vals, format = "f", digits = 1))
    text(x = bp, y = vals + 1, labels = lbls, srt = 90, adj = c(0, 0.5),
         cex = 0.70, col = "#1A1A1A", xpd = NA)
    mtext("Vehicle colour", side = 1, line = 3.4, cex = 0.75)
  }

  # Panel 6: Concise regional summary table for quick visual reference.
  par(mar = c(1.0, 1.2, 1.5, 0.3))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  rect(0, 0, 1, 1, col = "#F8F9FA", border = "grey75", lwd = 1)
  text(0.03, 0.93, "Favourite and Runner-Up Colours",
       adj = c(0, 0.5), font = 2, cex = 0.85, col = "#111111")

  # Table headers
  col_x <- c(0.03, 0.33, 0.52, 0.77)
  headers <- c("Region", "Vehicles", "1st", "2nd")
  text(col_x, 0.81, labels = headers, adj = c(0, 0.5), font = 2, cex = 0.75, col = "#222222")
  segments(0.03, 0.75, 0.97, 0.75, col = "grey65", lwd = 1)

  row_y <- seq(0.67, 0.23, length.out = length(panel_meta))
  for (i in seq_along(panel_meta)) {
    pm <- panel_meta[[i]]
    ord <- order(-counts_mat[pm$key, ], colnames(counts_mat))
    top2 <- paste0(tools::toTitleCase(colnames(counts_mat)[ord[1:2]]), " ",
                   formatC(pct_mat[pm$key, ord[1:2]], format = "f", digits = 1), "%")
    text(col_x, row_y[i],
         labels = c(sub(" Region$", "", pm$label),
                    format(totals_vec[pm$key], big.mark = ",", trim = TRUE), top2),
         adj = c(0, 0.5), font = c(1, 1, 2, 1), cex = 0.75, col = "#1A1A1A")
  }

  segments(0.03, 0.15, 0.97, 0.15, col = "grey75", lwd = 0.8)
  text(0.03, 0.08,
       paste0("Unmapped states: ", unmapped_n, "; missing colours: ", missing_colour_n),
       adj = c(0, 0.5), cex = 0.70, col = "grey25")

  mtext("Vehicle Colour Distribution by Malaysian Region, 2019-2026*",
        outer = TRUE, side = 3, line = 1.4, font = 2, cex = 1.05)
  mtext("Shared y-axis (%) across all five regions; bars ordered descending within each region",
        outer = TRUE, side = 3, line = 0.4, cex = 0.75, col = "grey30")
  mtext("*2026 covers January-October only; 2019-2025 are full calendar years. Source: JPJ via data.gov.my (eLearn@USM snapshot).",
        outer = TRUE, side = 1, line = 0.4, cex = 0.70)
  mtext(paste0("Denominator: all registrations in that region (total n = ",
               format(sum(totals_vec), big.mark = ",", trim = TRUE), "), excluding ",
               format(rakan_niaga_n, big.mark = ",", trim = TRUE), " Rakan Niaga rows."),
        outer = TRUE, side = 1, line = 1.4, cex = 0.70)
}
q3_plot_regions(
  q3_reg_col_counts, q3_reg_col_pct, q3_region_totals, q3_colour_palette,
  q3_rakan_niaga_n, q3_unmapped_n, q3_missing_colour_n,
  file.path("outputs", "q3_regional_colours.png")
)

# Q3 integrity assertions.
stopifnot(
  q3_unmapped_n == 0L,
  q3_missing_colour_n == 0L,
  nrow(q3_cars) + q3_rakan_niaga_n == q3_n_rows,
  sum(q3_reg_col_counts) == nrow(q3_cars),
  sum(q3_summary$registrations) == nrow(q3_cars),
  nrow(q3_reg_col_counts) == length(q3_regions),
  all(abs(rowSums(q3_reg_col_pct) - 100) < 1e-8)
)
message("Q3 checks passed: regional colour counts and shares reconcile across all five regions.")

# 4. Non-petrol vehicle adoption ---------------------------------------------
# Run Section 4 after Section 0 using in-memory cars, or standalone from
# outputs/cars_clean.csv. Fuel-label inspection and grouping stay local to Q4.
if (exists("cars", inherits = FALSE) && is.data.frame(cars) &&
    all(c("year", "fuel_raw") %in% names(cars))) {
  q4_data <- cars[, c("year", "fuel_raw"), drop = FALSE]
  q4_data$fuel_raw[!is.na(q4_data$fuel_raw) & q4_data$fuel_raw == ""] <- NA_character_
} else {
  q4_file <- file.path("outputs", "cars_clean.csv")
  if (!file.exists(q4_file)) stop("Q4 requires in-memory cars or outputs/cars_clean.csv.")
  q4_columns <- names(read.csv(q4_file, nrows = 0, check.names = FALSE))
  stopifnot(all(c("year", "fuel_raw") %in% q4_columns))
  q4_classes <- ifelse(q4_columns == "year", "integer",
                       ifelse(q4_columns == "fuel_raw", "character", "NULL"))
  q4_data <- read.csv(q4_file, colClasses = q4_classes, na.strings = "",
                      check.names = FALSE, strip.white = FALSE)
}
stopifnot(nrow(q4_data) > 0, !anyNA(q4_data$year), all(q4_data$year %in% 2019:2026))

# Q4(a): Inventory every unique raw fuel label and apply the analysis grouping.
# Grouping logic (derived strictly from observed labels in the 2019-2026* data):
# - Keep primary categories separate: petrol -> Petrol only; electric -> Electric;
#   hybrid_petrol -> Petrol hybrid; hybrid_diesel -> Diesel hybrid;
#   greendiesel -> Green diesel; diesel -> Diesel; hydrogen -> Hydrogen.
# - Combine rare dual-fuel variants with their base fuel family:
#   diesel_ng (1) -> Diesel; greendiesel_ng (9) -> Green diesel;
#   petrol_ng (97) & petrol_lng (24) -> Petrol + gas (bi-fuel petrol/gas).
# - Map opaque/missing labels (other = 14, plus any NA) to Unclassified so they
#   remain visible in the all-registrations denominator without guessing fuel type.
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

cat("\nQ4(a) number of unique raw fuel labels:", nrow(q4_label_counts), "\n\n")
cat("Raw labels and their registration counts:\n")
print(q4_label_counts[c("fuel_label", "registrations")], row.names = FALSE)
cat("\nGrouped totals across the eight supplied years:\n")
print(q4a_group_counts, row.names = FALSE)
cat("\nQ4(a) label-to-group decisions:\n")
print(q4_label_counts[c("fuel_label", "fuel_group")], row.names = FALSE)

# Q4(b): Annual counts and percentage shares by Q4(a) fuel group (2019-2026*).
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
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
write.csv(q4_annual, file.path("outputs", "q4_annual_fuel.csv"), row.names = FALSE)

# Visuals 4a & 4b: Three-panel annual line charts separating Petrol only,
# mid-tier non-petrol groups, and rare/unclassified groups onto distinct y-axis
# scales so non-petrol adoption trends are clearly visible.
q4_panel1 <- "Petrol only"
q4_panel2 <- c("Green diesel", "Electric", "Petrol hybrid", "Diesel")
q4_panel3 <- c("Diesel hybrid", "Petrol + gas", "Unclassified", "Hydrogen")
stopifnot(setequal(c(q4_panel1, q4_panel2, q4_panel3), q4_groups))

q4_colours <- c(
  "Petrol only"   = "#222222",
  "Green diesel"  = "#009E73",
  "Electric"      = "#0072B2",
  "Petrol hybrid" = "#D55E00",
  "Diesel"        = "#CC79A7",
  "Diesel hybrid" = "#882255",
  "Petrol + gas"  = "#E69F00",
  "Unclassified"  = "#666666",
  "Hydrogen"      = "#56B4E9"
)
q4_lty <- c(
  "Petrol only"   = 1,
  "Green diesel"  = 1,
  "Electric"      = 1,
  "Petrol hybrid" = 2,
  "Diesel"        = 4,
  "Diesel hybrid" = 1,
  "Petrol + gas"  = 2,
  "Unclassified"  = 4,
  "Hydrogen"      = 3
)
q4_pch <- c(
  "Petrol only"   = 16,
  "Green diesel"  = 17,
  "Electric"      = 15,
  "Petrol hybrid" = 18,
  "Diesel"        = 1,
  "Diesel hybrid" = 16,
  "Petrol + gas"  = 17,
  "Unclassified"  = 15,
  "Hydrogen"      = 18
)

q4_plot <- function(values, filename, title, percentage = FALSE) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 6.2, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  par(mfrow = c(3, 1), oma = c(2.4, 0, 1.8, 0))
  par(cex = 1, mar = c(2.9, 4.6, 1.6, 8.0), mgp = c(1.9, 0.5, 0), tcl = -0.25)

  panels <- list(
    list(groups = q4_panel1,
         title = "Panel A: Petrol only (dominant baseline fuel)"),
    list(groups = q4_panel2,
         title = "Panel B: Mid-tier non-petrol groups (separate y-axis scale)"),
    list(groups = q4_panel3,
         title = "Panel C: Rare / unclassified groups (separate y-axis scale)")
  )

  for (p in panels) {
    g <- p$groups
    panel_values <- values[, g, drop = FALSE]
    y_upper <- max(panel_values) * 1.18 + .Machine$double.eps
    if (percentage && max(panel_values) > 80) y_upper <- 105
    matplot(q4_years, panel_values, type = "o",
            lty = q4_lty[g], pch = q4_pch[g], col = q4_colours[g],
            lwd = 1.8, cex = 0.75, xaxt = "n", yaxt = "n",
            ylim = c(0, y_upper), xlab = "", ylab = "",
            panel.first = grid(nx = NA, ny = NULL, col = "grey88", lty = "dotted"))
    title(main = p$title, line = 0.5, cex.main = 0.9)
    axis(1, at = q4_years, labels = c(2019:2025, "2026*"), cex.axis = 0.8)
    q4_ticks <- axTicks(2)
    q4_tick_labels <- if (percentage) {
      format(q4_ticks, scientific = FALSE, trim = TRUE, digits = 3)
    } else {
      format(round(q4_ticks), big.mark = ",", scientific = FALSE, trim = TRUE)
    }
    axis(2, at = q4_ticks, labels = q4_tick_labels, las = 1, cex.axis = 0.8)
    mtext("Registration year", side = 1, line = 1.6, cex = 0.8)
    mtext(if (percentage) "Share of registrations (%)" else "Registrations (vehicles)",
          side = 2, line = 3.5, cex = 0.8)
    usr <- par("usr")
    legend(x = usr[2] + (usr[2] - usr[1]) * 0.025, y = usr[4],
           xjust = 0, yjust = 1, xpd = NA,
           legend = g, col = q4_colours[g], lty = q4_lty[g], pch = q4_pch[g],
           lwd = 1.8, bty = "n", cex = 0.85, y.intersp = 1.2)
  }

  mtext(title, outer = TRUE, side = 3, line = 0.5, font = 2, cex = 1.05)
  mtext("*2026 covers January-October only; 2019-2025 are full calendar years. Source: JPJ via data.gov.my (eLearn@USM snapshot).",
        outer = TRUE, side = 1, line = 0.3, cex = 0.70)
  footnote_line2 <- if (percentage) {
    "Denominator: all retained registrations in each year (including Unclassified). Separate y-axis scales per panel."
  } else {
    "Raw annual registration counts (vehicles), including Unclassified. Separate y-axis scales per panel."
  }
  mtext(footnote_line2, outer = TRUE, side = 1, line = 1.3, cex = 0.70)
}
q4_plot(q4_counts, file.path("outputs", "q4_fuel_counts.png"),
        "Annual Vehicle Registration Counts by Fuel Group, 2019-2026")
q4_plot(q4_percent, file.path("outputs", "q4_fuel_percentages.png"),
        "Annual Vehicle Registration Shares by Fuel Group, 2019-2026", TRUE)

# Q4(b) integrity assertions.
q4_baseline <- read.csv(file.path("outputs", "cleaning_summary.csv"))
stopifnot(sum(q4_counts) == nrow(q4_data),
          all(q4_totals == q4_baseline$retained[match(q4_years, q4_baseline$source_year)]),
          all(abs(rowSums(q4_percent) - 100) < 1e-8),
          sum(q4_annual$registrations) == nrow(q4_data))
message("Q4(b) checks passed: annual counts and percentages reconcile to all registrations.")

# Q4(c): Key numerical summary supporting the count-vs-share narrative and
# dealership inventory recommendation in the report.
# Non-petrol (classified) excludes Petrol only and Unclassified; percentages
# use all retained registrations per year (including Unclassified).
q4_non_petrol_groups <- setdiff(q4_groups, c("Petrol only", "Unclassified"))
q4_non_petrol_counts <- rowSums(q4_counts[, q4_non_petrol_groups, drop = FALSE])
q4_non_petrol_pct <- q4_non_petrol_counts / q4_totals * 100

q4c_summary <- data.frame(
  year = c(as.character(2019:2025), "2026*"),
  total = as.integer(q4_totals),
  petrol_only = as.integer(q4_counts[, "Petrol only"]),
  petrol_pct = round(as.numeric(q4_percent[, "Petrol only"]), 2),
  non_petrol = as.integer(q4_non_petrol_counts),
  non_petrol_pct = round(as.numeric(q4_non_petrol_pct), 2),
  electric = as.integer(q4_counts[, "Electric"]),
  electric_pct = round(as.numeric(q4_percent[, "Electric"]), 2),
  petrol_hybrid = as.integer(q4_counts[, "Petrol hybrid"]),
  petrol_hybrid_pct = round(as.numeric(q4_percent[, "Petrol hybrid"]), 2),
  green_diesel = as.integer(q4_counts[, "Green diesel"]),
  green_diesel_pct = round(as.numeric(q4_percent[, "Green diesel"]), 2),
  unclassified = as.integer(q4_counts[, "Unclassified"]),
  row.names = NULL,
  stringsAsFactors = FALSE
)
cat("\nQ4(c) annual fuel-mix summary (2019-2026*; non_petrol excludes Petrol only & Unclassified):\n")
print(q4c_summary, row.names = FALSE)

# Highlight full-year 2025 vs. partial 2026* (Jan-Oct) and 2019-2026* shifts.
cat(sprintf(
  "\nQ4(c) key shifts (2019 -> 2025 full year -> 2026* Jan-Oct):\n  Total registrations: %s -> %s -> %s (2026* is partial year)\n  Non-petrol share:    %.2f%% -> %.2f%% -> %.2f%% (+%.2f pp vs. 2019)\n  Electric:            %s (%.2f%%) -> %s (%.2f%%) -> %s (%.2f%%)\n  Petrol hybrid:       %s (%.2f%%) -> %s (%.2f%%) -> %s (%.2f%%)\n  Green diesel:        %s (%.2f%%) -> %s (%.2f%%) -> %s (%.2f%%; peak %s in 2023)\n",
  format(q4_totals["2019"], big.mark = ","),
  format(q4_totals["2025"], big.mark = ","),
  format(q4_totals["2026"], big.mark = ","),
  q4_non_petrol_pct["2019"], q4_non_petrol_pct["2025"], q4_non_petrol_pct["2026"],
  q4_non_petrol_pct["2026"] - q4_non_petrol_pct["2019"],
  format(q4_counts["2019", "Electric"], big.mark = ","), q4_percent["2019", "Electric"],
  format(q4_counts["2025", "Electric"], big.mark = ","), q4_percent["2025", "Electric"],
  format(q4_counts["2026", "Electric"], big.mark = ","), q4_percent["2026", "Electric"],
  format(q4_counts["2019", "Petrol hybrid"], big.mark = ","), q4_percent["2019", "Petrol hybrid"],
  format(q4_counts["2025", "Petrol hybrid"], big.mark = ","), q4_percent["2025", "Petrol hybrid"],
  format(q4_counts["2026", "Petrol hybrid"], big.mark = ","), q4_percent["2026", "Petrol hybrid"],
  format(q4_counts["2019", "Green diesel"], big.mark = ","), q4_percent["2019", "Green diesel"],
  format(q4_counts["2025", "Green diesel"], big.mark = ","), q4_percent["2025", "Green diesel"],
  format(q4_counts["2026", "Green diesel"], big.mark = ","), q4_percent["2026", "Green diesel"],
  format(max(q4_counts[, "Green diesel"]), big.mark = ",")
))

# 5. Brand country of origin -------------------------------------------------
# Run Section 5 after Section 0 using in-memory cars, or standalone from
# outputs/cars_clean.csv. Label normalization and origin mapping stay local to Q5.
#
# Q5(a) Classification rule: historical brand country of origin (not corporate
# parent, manufacturing plant, or local CKD assembly). Key mapping references:
# - Proton / Perodua: https://www.proton.com/en/corporate/about-us ;
#   https://www.perodua.com.my/corporate-info/about-us.html
# - MG / SAIC: https://www.mgmalaysia.com/about-us/ ;
#   https://www.saicmotor.com/english/history/r1.html
# - Volvo / Polestar: https://www.volvocars.com/al/media/this-is-volvo-cars/ ;
#   https://www.polestar.com/global/about/
# - Mini / Rolls-Royce / Lotus / JLR: https://www.bmwgroup.com/en/company/history.html ;
#   https://www.lotuscars.com/ ; https://www.jlr.com/company/our-heritage
# - Smart: https://uk.smart.com/en/about-us/
# - Bison (exception: mapped by its Chinese manufacturer, not its Malaysian
#   distribution name): https://www.dsf.my/2013/07/bison-savanna-pickup-in-malaysia-from-rm79888-00-for-the-4x4-model/ ;
#   https://www.angkatanmotor.com.my/index.php/about
# - CAM: https://www.cammalaysia.com.my/
# - SAIC Maxus / Denza / Borgward / LEVC / Bufori / TD2000:
#   https://www.saicmaxus.com/ ; https://www.denza.com/ ;
#   https://en.wikipedia.org/wiki/Borgward ; https://www.levc.com/about-us/ ;
#   https://www.bufori.com/ ; https://en.wikipedia.org/wiki/TD_2000
if (exists("cars", inherits = FALSE) && is.data.frame(cars) &&
    all(c("year", "maker_raw") %in% names(cars))) {
  q5_data <- cars[, c("year", "maker_raw"), drop = FALSE]
} else {
  q5_file <- file.path("outputs", "cars_clean.csv")
  if (!file.exists(q5_file)) stop("Q5 requires in-memory cars or outputs/cars_clean.csv.")
  q5_columns <- names(read.csv(q5_file, nrows = 0, check.names = FALSE))
  stopifnot(all(c("year", "maker_raw") %in% q5_columns))
  q5_classes <- ifelse(q5_columns == "year", "integer",
                       ifelse(q5_columns == "maker_raw", "character", "NULL"))
  q5_data <- read.csv(q5_file, colClasses = q5_classes, na.strings = NULL,
                      check.names = FALSE, strip.white = FALSE)
}
q5_n_rows <- nrow(q5_data)
stopifnot(q5_n_rows > 0, !anyNA(q5_data$year))

# Q5(a): Preserve maker_raw unchanged; normalize whitespace and case on unique labels.
q5_raw_unique <- unique(q5_data$maker_raw)
q5_norm_unique <- toupper(trimws(gsub("[[:space:]]+", " ", q5_raw_unique)))
q5_norm_unique[!is.na(q5_norm_unique) & q5_norm_unique == ""] <- NA_character_
q5_data$maker_norm <- q5_norm_unique[match(q5_data$maker_raw, q5_raw_unique)]
cat("\nQ5 distinct maker labels: ", length(q5_raw_unique), " raw -> ",
    length(unique(q5_norm_unique)), " after normalisation\n", sep = "")

# Explicit maker-to-origin_country lookup covering all 151 normalized makers.
q5_country_makers <- list(
  "Malaysia" = c(
    "PERODUA", "PROTON", "CAM", "GO AUTO", "BOON KOON", "INOKOM", "HICOM",
    "NAZA"
  ),
  "Japan" = c(
    "TOYOTA", "HONDA", "MITSUBISHI", "MAZDA", "NISSAN", "ISUZU", "LEXUS",
    "SUBARU", "SUZUKI", "DAIHATSU", "MITSUOKA", "INFINITI", "ACURA", "DATSUN"
  ),
  "Germany" = c(
    "MERCEDES BENZ", "BMW", "VOLKSWAGEN", "PORSCHE", "AUDI", "BORGWARD",
    "MERCEDES-MAYBACH", "OPEL", "RUF"
  ),
  "China" = c(
    "CHERY", "BYD", "GREAT WALL", "JETOUR", "ZEEKR", "XPENG", "FOTON", "GAC",
    "WESTSTAR MAXUS", "LEAPMOTOR", "DENZA", "TQ WULING", "DONG FENG", "NETA",
    "KING LONG XIAMEN", "MAXUS", "HIGER", "JAECOO", "GAC AION", "XIAMEN",
    "JAC", "SHINERAY", "BAW", "BISON", "GAC MOTOR", "FODAY", "YANGTSE",
    "OMODA", "JINBEI", "ZXAUTO", "GOLDEN DRAGON", "BAIC", "DFSK", "LEPAS",
    "HUANGHAI", "JMC", "CHANA", "GAC HYPTEC", "HYCANN", "JOYLONG", "SKYWORTH",
    "ALLENBUS", "EVEASY", "ROX", "SERES"
  ),
  "United States" = c(
    "FORD", "TESLA", "JEEP", "CHEVROLET", "CHRYSLER", "DODGE", "CADILLAC",
    "HUMMER", "PONTIAC", "BUICK", "GMC", "LINCOLN", "DELOREAN"
  ),
  "United Kingdom" = c(
    "MINI", "LAND ROVER", "MG", "BENTLEY", "LOTUS", "ROLLS ROYCE", "JAGUAR",
    "MCLAREN", "ASTON MARTIN", "AUSTIN", "CATERHAM", "LEVC", "TRIUMPH",
    "AK SPORTSCAR", "ARIEL LEADER", "BEAUFORD", "CARBODIES", "HILLMAN",
    "INEOS", "MARCOS", "MG ROVER", "MORGAN", "MORRIS", "STANDARD"
  ),
  "South Korea" = c("KIA", "HYUNDAI", "GENESIS", "SSANGYONG"),
  "Sweden" = c("VOLVO", "POLESTAR", "SAAB"),
  "France" = c("PEUGEOT", "RENAULT", "CITROEN", "DS AUTOMOBILES", "ALPINE"),
  "Italy" = c(
    "LAMBORGHINI", "FERRARI", "MASERATI", "ALFA ROMEO", "FIAT", "LANCIA",
    "ABARTH"
  ),
  "Switzerland" = c("SMART", "MICROLINO"),
  "India" = c("TATA", "MAHINDRA"),
  "Australia" = c("BUFORI MALAYSIA", "TD CARS", "HOLDEN"),
  "Vietnam" = c("VINFAST"),
  "Austria" = c("KTM", "PINZGAUER"),
  "Russia" = c("AURUS"),
  "Turkey" = c("TOGG"),
  "Unknown/Unclassified" = c(
    "DAIMLER", "JMS", "FARID", "SUTTON", "XINNENG", "DODGE/COMMER",
    "AVELING BARFORD"
  )
)

q5_maker_lookup <- data.frame(
  maker_norm = unlist(q5_country_makers, use.names = FALSE),
  origin_country = rep(names(q5_country_makers), lengths(q5_country_makers)),
  stringsAsFactors = FALSE
)
stopifnot(!anyDuplicated(q5_maker_lookup$maker_norm),
          nrow(q5_maker_lookup) == 151L)

# Apply mapping via match() so transactions cannot be duplicated or dropped.
q5_match <- match(q5_data$maker_norm, q5_maker_lookup$maker_norm)
q5_unlisted <- is.na(q5_match)
q5_data$origin_country <- ifelse(q5_unlisted, "Unknown/Unclassified",
                                 q5_maker_lookup$origin_country[q5_match])
if (any(q5_unlisted)) {
  q5_unlisted_tab <- as.data.frame(
    table(q5_data$maker_raw[q5_unlisted], useNA = "ifany"),
    stringsAsFactors = FALSE
  )
  names(q5_unlisted_tab) <- c("maker_raw", "registrations")
  cat("\nQ5 warning - unexpected/missing/unlisted maker labels mapped to Unknown/Unclassified:\n")
  print(q5_unlisted_tab, row.names = FALSE)
} else {
  cat("\nQ5 unlisted/missing maker labels: 0 (all observed normalized makers covered by lookup).\n")
}

# Export observed normalized maker mapping with total registration counts.
q5_maker_tab <- table(q5_data$maker_norm, useNA = "ifany")
q5_maker_summary <- data.frame(
  maker_norm = names(q5_maker_tab),
  registrations = as.integer(q5_maker_tab),
  stringsAsFactors = FALSE
)
q5_mk_match <- match(q5_maker_summary$maker_norm, q5_maker_lookup$maker_norm)
q5_maker_summary$origin_country <- ifelse(
  is.na(q5_mk_match), "Unknown/Unclassified",
  q5_maker_lookup$origin_country[q5_mk_match]
)
q5_maker_summary <- q5_maker_summary[
  order(-q5_maker_summary$registrations, q5_maker_summary$maker_norm),
  c("maker_norm", "origin_country", "registrations")
]
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)
write.csv(q5_maker_summary, file.path("outputs", "q5_maker_mapping.csv"),
          row.names = FALSE)

# Q5(b): Annual registrations and percentage shares across 2019-2026* (all rows).
q5_years <- 2019:2026
q5_countries <- names(q5_country_makers)
stopifnot(setequal(sort(unique(q5_data$year)), q5_years),
          nrow(q5_data) == q5_n_rows,
          !anyNA(q5_data$origin_country))

q5_counts <- table(
  factor(q5_data$year, levels = q5_years),
  factor(q5_data$origin_country, levels = q5_countries)
)
q5_totals <- rowSums(q5_counts)
q5_percent <- sweep(q5_counts, 1, q5_totals, "/") * 100

q5_annual <- as.data.frame(q5_counts, stringsAsFactors = FALSE)
names(q5_annual) <- c("year", "origin_country", "registrations")
q5_annual$year <- as.integer(q5_annual$year)
q5_annual$total_registrations <- rep(as.numeric(q5_totals),
                                     times = ncol(q5_counts))
q5_annual$percentage <- as.vector(q5_percent)
write.csv(q5_annual, file.path("outputs", "q5_annual_country_share.csv"),
          row.names = FALSE)

# Compute 2019-to-2026* percentage-point change (unrounded); exclude Unknown/Unclassified from ranking.
q5_change <- data.frame(
  origin_country = q5_countries,
  registrations_2019 = as.integer(q5_counts["2019", ]),
  share_2019 = as.numeric(q5_percent["2019", ]),
  registrations_2026 = as.integer(q5_counts["2026", ]),
  share_2026 = as.numeric(q5_percent["2026", ]),
  percentage_point_change = as.numeric(q5_percent["2026", ] - q5_percent["2019", ]),
  stringsAsFactors = FALSE
)
q5_change <- q5_change[order(-q5_change$percentage_point_change,
                             q5_change$origin_country), ]
write.csv(q5_change, file.path("outputs", "q5_country_share_change.csv"),
          row.names = FALSE)

q5_ranked <- q5_change[q5_change$origin_country != "Unknown/Unclassified", ]
q5_max_gain <- max(q5_ranked$percentage_point_change)
q5_min_decline <- min(q5_ranked$percentage_point_change)
q5_gain_rows <- q5_ranked[
  abs(q5_ranked$percentage_point_change - q5_max_gain) < 1e-12,
]
q5_decline_rows <- q5_ranked[
  abs(q5_ranked$percentage_point_change - q5_min_decline) < 1e-12,
]

cat("\nQ5(b) Largest gain (2019 to 2026*, Jan-Oct 2026; unrounded pp):\n")
print(q5_gain_rows, row.names = FALSE)
cat("\nQ5(b) Steepest decline (2019 to 2026*, Jan-Oct 2026; unrounded pp):\n")
print(q5_decline_rows, row.names = FALSE)

# Brand-level shares behind the country shifts (percentage of all registrations).
q5_brand_counts <- table(factor(q5_data$year, levels = q5_years), q5_data$maker_norm)
q5_brand_pct <- sweep(q5_brand_counts, 1, q5_totals, "/") * 100
q5_key_brands <- c("PERODUA", "PROTON", "TOYOTA", "HONDA", "CHERY", "JETOUR", "BYD")
q5_drivers <- data.frame(
  maker = q5_key_brands,
  share_2019 = round(as.numeric(q5_brand_pct["2019", q5_key_brands]), 2),
  share_2026 = round(as.numeric(q5_brand_pct["2026", q5_key_brands]), 2),
  change_pp = round(as.numeric(q5_brand_pct["2026", q5_key_brands] -
                                 q5_brand_pct["2019", q5_key_brands]), 2),
  stringsAsFactors = FALSE
)
cat("\nQ5(b) brand-level shares behind the country shifts (%, 2019 vs. 2026*):\n")
print(q5_drivers, row.names = FALSE)

# Sensitivity check: would the largest gain differ if the Chinese-owned MG and
# Volvo were counted under China instead of their historical brand origin?
q5_alt_china <- q5_percent[, "China"] + rowSums(q5_brand_pct[, c("MG", "VOLVO")])
cat(sprintf("\nQ5(b) China gain if MG and Volvo were counted as Chinese: %.2f%% -> %.2f%% (%+.2f pp)\n",
            q5_alt_china["2019"], q5_alt_china["2026"],
            q5_alt_china["2026"] - q5_alt_china["2019"]))

# Visual 5: Three-panel base R line chart covering all origin countries and
# Unknown/Unclassified on tier-appropriate y-axis scales.
q5_max_annual <- apply(q5_percent, 2, max)
q5_panel1 <- names(sort(q5_max_annual[q5_max_annual >= 15], decreasing = TRUE))
q5_panel2 <- names(sort(q5_max_annual[q5_max_annual >= 0.25 & q5_max_annual < 15],
                        decreasing = TRUE))
q5_panel3 <- names(sort(q5_max_annual[q5_max_annual < 0.25], decreasing = TRUE))
stopifnot(setequal(c(q5_panel1, q5_panel2, q5_panel3), q5_countries))

q5_palette <- setNames(
  c(
    "#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9",
    "#004D40", "#882255", "#332288", "#AA4499", "#44AA99", "#999933",
    "#661100", "#6699CC", "#888888", "#117733", "#DDCC77", "#000000"
  ),
  c(q5_panel1, q5_panel2, q5_panel3)
)
q5_lty <- setNames(
  rep(c(1, 2, 4, 5, 1, 2, 4, 5, 3), length.out = length(q5_countries)),
  c(q5_panel1, q5_panel2, q5_panel3)
)
q5_pch <- setNames(
  rep(c(16, 17, 15, 18, 1, 2, 0, 5, 4), length.out = length(q5_countries)),
  c(q5_panel1, q5_panel2, q5_panel3)
)

q5_plot_panels <- function(values, filename) {
  # Drawn at the report's 6.5-inch text width, so cex x 10 is the printed point size.
  png(filename, width = 6.5, height = 6.4, units = "in", res = 320, pointsize = 10)
  on.exit(dev.off())
  par(mfrow = c(3, 1), oma = c(3.4, 0, 1.8, 0))
  par(cex = 1, mar = c(2.9, 3.9, 1.6, 9.9), mgp = c(1.9, 0.5, 0), tcl = -0.25)
  panels <- list(
    list(groups = q5_panel1,
         title = "Panel A: Major origin countries (peak share >= 15%)"),
    list(groups = q5_panel2,
         title = "Panel B: Mid-tier origin countries (peak share 0.25% to < 15%)"),
    list(groups = q5_panel3,
         title = "Panel C: Small-share origins and Unknown (peak share < 0.25%)")
  )
  for (p in panels) {
    g <- p$groups
    sub_vals <- values[, g, drop = FALSE]
    y_upper <- max(sub_vals) * 1.18 + .Machine$double.eps
    matplot(q5_years, sub_vals, type = "o",
            lty = q5_lty[g], pch = q5_pch[g], col = q5_palette[g],
            lwd = 1.8, cex = 0.75, xaxt = "n", yaxt = "n",
            ylim = c(0, y_upper), xlab = "", ylab = "",
            panel.first = grid(nx = NA, ny = NULL, col = "grey88", lty = "dotted"))
    title(main = p$title, line = 0.5, cex.main = 0.85)
    axis(1, at = q5_years, labels = c(2019:2025, "2026*"), cex.axis = 0.8)
    ticks <- axTicks(2)
    axis(2, at = ticks,
         labels = format(ticks, scientific = FALSE, trim = TRUE, digits = 3),
         las = 1, cex.axis = 0.8)
    mtext("Registration year", side = 1, line = 1.6, cex = 0.8)
    mtext("Share of registrations (%)", side = 2, line = 2.8, cex = 0.8)
    usr <- par("usr")
    legend(x = usr[2] + (usr[2] - usr[1]) * 0.025, y = usr[4],
           xjust = 0, yjust = 1, xpd = NA,
           legend = g, col = q5_palette[g], lty = q5_lty[g], pch = q5_pch[g],
           lwd = 1.8, bty = "n", cex = 0.8, y.intersp = 1.1)
  }
  mtext("Annual Share of Vehicle Registrations by Brand Country of Origin, 2019-2026",
        outer = TRUE, side = 3, line = 0.5, font = 2, cex = 1.05)
  mtext("*2026 covers January-October only; 2019-2025 are full calendar years. Source: JPJ via data.gov.my (eLearn@USM snapshot).",
        outer = TRUE, side = 1, line = 0.3, cex = 0.70)
  mtext("Denominator: all retained registrations in each year (including Rakan Niaga and Unknown/Unclassified).",
        outer = TRUE, side = 1, line = 1.3, cex = 0.70)
  mtext("Separate y-axis scales per panel.", outer = TRUE, side = 1, line = 2.3, cex = 0.70)
}
q5_plot_panels(q5_percent, file.path("outputs", "q5_country_share.png"))

# Q5 integrity assertions.
stopifnot(sum(q5_counts) == nrow(q5_data),
          sum(q5_annual$registrations) == nrow(q5_data),
          sum(q5_maker_summary$registrations) == nrow(q5_data),
          nrow(q5_annual) == length(q5_years) * length(q5_countries),
          all(abs(rowSums(q5_percent) - 100) < 1e-8),
          nrow(q5_gain_rows) >= 1L,
          nrow(q5_decline_rows) >= 1L)
if (file.exists(file.path("outputs", "cleaning_summary.csv"))) {
  q5_baseline <- read.csv(file.path("outputs", "cleaning_summary.csv"))
  stopifnot(all(q5_totals == q5_baseline$retained[match(q5_years, q5_baseline$source_year)]))
}
message("Q5 checks passed: 151 makers mapped, annual shares reconcile to 100% across 2019-2026.")
