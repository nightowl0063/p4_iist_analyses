
library(data.table)

iist_root <- here::here()
sleep_root <- iist_root
sleep_source <- "json"   # "json", "csv" or "none" to skip the Fitbit analysis
end_is_last_night <- FALSE   # TRUE only if WR_end and SR_end are final bedtime dates

iist_data <- file.path(iist_root, "data")
sleep_data <- file.path(sleep_root, "data")
out <- file.path(iist_root, "output", "5a_descriptives")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# 1. Reproduce the IIST analysis sample -------------------------------------

if (!exists("IST_data_exAC")) {
  load(file.path(iist_root, "output", "all_trial_data.RData"))
}

trials <- as.data.table(IST_data_exAC)[PtID != "R005", .(
  PtID = as.character(PtID),
  condition = as.character(condition),
  session = as.character(session),
  trial_id, nCovered, coins
)]

sessions <- trials[, .(n_trials = .N), by = .(PtID, condition, session)]

stopifnot(
  !anyNA(trials[, .(PtID, condition, session, trial_id, nCovered)]),
  all(sessions$condition %in% c("WR", "SR")),
  all(sessions$session %in% c("first", "second")),
  !anyDuplicated(trials, by = c("PtID", "session", "trial_id")),
  !anyDuplicated(sessions, by = c("PtID", "condition")),
  !anyDuplicated(sessions, by = c("PtID", "session")),
  uniqueN(sessions$PtID) == 35L,
  nrow(sessions) == 67L,
  all(sessions$n_trials == 64L)
)

sessions[, first_condition := fifelse(
  session == "first", condition, fifelse(condition == "WR", "SR", "WR")
)]

paired <- sessions[, .N, by = .(PtID, first_condition)][N == 2L, .(PtID, first_condition)]
stopifnot(nrow(paired) == 32L)

print(sessions[, .(n_sessions = .N), by = .(condition, session)])
print(paired[, .(n_paired = .N), by = first_condition])
fwrite(sessions, file.path(out, "analysis_sessions.csv"))

# 2. Concealed cells and final coin balances --------------------------------

# Count each experimental trial once per set, regardless of how often it was played.
set_files <- file.path(iist_data, c("t1_set.csv", "t2_set.csv"))
if (!all(file.exists(set_files))) {
  set_files <- file.path(iist_data, c("t1_set(1).csv", "t2_set(1).csv"))
}

if (all(file.exists(set_files))) {
  set1 <- fread(set_files[1], select = c("trial_no", "n_covered", "attCheck"))
  set2 <- fread(set_files[2], select = c("trial_no", "n_covered", "attCheck"))
  sets <- rbindlist(list(set1, set2), idcol = "trial_set")
  
  stopifnot(
    !anyNA(sets),
    !anyDuplicated(sets, by = c("trial_set", "trial_no")),
    all(sets[, .N, by = trial_set]$N == 70L),
    all(sets[attCheck == 0, .N, by = trial_set]$N == 64L),
    sum(sets$attCheck == 0) == 128L
  )
  
  experimental <- sets[attCheck == 0]
  cells <- experimental[, .(
    trials = .N, mean = mean(n_covered), sd = sd(n_covered),
    min = min(n_covered), max = max(n_covered)
  )]
  distribution <- experimental[, .(trials = .N), by = n_covered][order(n_covered)]
  distribution[, percent := 100 * trials / sum(trials)]
  
  print(cells)
  print(distribution)
  fwrite(cells, file.path(out, "concealed_cells.csv"))
  fwrite(distribution, file.path(out, "concealed_cells_distribution.csv"))
} else {
  warning("Concealed-cell summary skipped. Check t1_set.csv and t2_set.csv.")
}

# Trial 70 contains the final balance, including the initial 100 coins.
balances <- trials[trial_id == 70, .(PtID, condition, session, coins)]
stopifnot(nrow(balances) == nrow(sessions), all(is.finite(balances$coins)))

coins_by_session <- balances[, .(
  n = .N, mean_coins = mean(coins), sd_coins = sd(coins)
), by = .(condition, session)][order(session, condition)]

coins_by_condition <- balances[, .(
  n = .N, mean_coins = mean(coins), sd_coins = sd(coins)
), by = condition]

print(coins_by_session)
print(coins_by_condition)
fwrite(coins_by_session, file.path(out, "coins_by_session.csv"))
fwrite(coins_by_condition, file.path(out, "coins_by_condition.csv"))

# 3. Read the four protocol dates ------------------------------------------

# Include only participants who contributed both IIST sessions, regardless of
# whether the administrative 'completed' field is blank.
demo_file <- file.path(iist_data, "pt_demographic.csv")
if (!file.exists(demo_file)) demo_file <- file.path(sleep_data, "pt_demographic.csv")

date_cols <- c("WR_start", "WR_end", "SR_start", "SR_end")
demo <- fread(demo_file, select = c("PtID", "first_condition", date_cols),
              colClasses = "character", na.strings = c("", "NA", "N/A"))

demo[, PtID := toupper(trimws(PtID))]
demo[, first_condition := toupper(trimws(first_condition))]
demo <- demo[PtID %in% paired$PtID]
stopifnot(!anyDuplicated(demo$PtID))

intervals <- merge(paired, demo, by = "PtID", all.x = TRUE,
                   suffixes = c("", "_demo"))

bad_order <- intervals[is.na(first_condition_demo) | first_condition != first_condition_demo]
if (nrow(bad_order)) {
  print(bad_order[, .(PtID, first_condition, first_condition_demo)])
  stop("Check missing demographic records or disagreements in condition order.")
}
intervals[, first_condition_demo := NULL]

# Read day/month/year, ISO dates or Windows Excel serial dates.
# Do not convert timestamps to UTC, as only the local calendar date matters.
for (col in date_cols) {
  raw_date <- trimws(intervals[[col]])
  if (any(grepl("^#+$", raw_date))) {
    stop("Literal hashes in ", col, ". Re-export the underlying dates from Excel.")
  }
  
  value <- sub("[T ].*$", "", raw_date)
  value <- gsub("[-.]", "/", value)
  parsed <- as.IDate(rep(NA_character_, length(value)), format = "%Y/%m/%d")
  
  dmy <- grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", value)
  dmy_short <- grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2}$", value)
  ymd <- grepl("^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$", value)
  excel <- grepl("^[0-9]{5}([.][0-9]+)?$", raw_date)
  
  parsed[dmy] <- as.IDate(value[dmy], format = "%d/%m/%Y")
  parsed[dmy_short] <- as.IDate(value[dmy_short], format = "%d/%m/%y")
  parsed[ymd] <- as.IDate(value[ymd], format = "%Y/%m/%d")
  parsed[excel] <- as.IDate(floor(as.numeric(raw_date[excel])), origin = "1899-12-30")
  
  if (anyNA(parsed)) {
    ids <- paste(intervals$PtID[is.na(parsed)], collapse = ", ")
    stop("Missing or invalid ", col, " for ", ids, ". Check the CSV.")
  }
  set(intervals, j = col, value = parsed)
}

# 4. Days off between protocols and days between testing sessions -----------

# Start = evening of the first wash-in night. End = morning of cognitive testing.
# Starting the second wash-in on the first test day means zero days off.
intervals[, first_start := fifelse(first_condition == "WR", WR_start, SR_start)]
intervals[, first_test := fifelse(first_condition == "WR", WR_end, SR_end)]
intervals[, second_start := fifelse(first_condition == "WR", SR_start, WR_start)]
intervals[, second_test := fifelse(first_condition == "WR", SR_end, WR_end)]

# Only use this option when the CSV records the last bedtime date as the end.
if (end_is_last_night) {
  intervals[, first_test := first_test + 1L]
  intervals[, second_test := second_test + 1L]
}

intervals[, first_nights := as.integer(first_test - first_start)]
intervals[, second_nights := as.integer(second_test - second_start)]
intervals[, gap_days := as.integer(second_start - first_test)]
intervals[, interval_days := as.integer(second_test - first_test)]
intervals[, extra_days := second_nights - 12L]

setorder(intervals, PtID)
fwrite(intervals, file.path(out, "intervals_by_participant.csv"))

# Each protocol includes five wash-in nights and seven experimental nights.
# Flag short protocols instead of silently correcting the dates.
invalid <- intervals[gap_days < 0L | first_nights < 12L | second_nights < 12L]
if (nrow(invalid)) {
  print(invalid[, .(PtID, first_condition, first_nights, second_nights, gap_days)])
  stop("Check protocol dates and the end_is_last_night setting. See intervals_by_participant.csv.")
}

gap_summary <- intervals[, .(
  n = .N, mean_days = mean(gap_days), sd_days = sd(gap_days),
  median_days = median(gap_days), min_days = min(gap_days), max_days = max(gap_days),
  back_to_back = sum(gap_days == 0),
  one_to_seven = sum(gap_days %between% c(1, 7)),
  over_seven = sum(gap_days > 7)
)]

gap_distribution <- intervals[, .N, by = .(first_condition, gap_days)]
setorder(gap_distribution, first_condition, gap_days)

interval_summary <- intervals[, .(
  n = .N, mean_days = mean(interval_days), sd_days = sd(interval_days),
  median_days = median(interval_days), min_days = min(interval_days),
  max_days = max(interval_days)
)]

intervals_by_order <- intervals[, .(
  n = .N, back_to_back = sum(gap_days == 0),
  mean_gap = mean(gap_days), sd_gap = sd(gap_days),
  min_gap = min(gap_days), max_gap = max(gap_days),
  mean_interval = mean(interval_days), sd_interval = sd(interval_days),
  min_interval = min(interval_days), max_interval = max(interval_days)
), by = first_condition]

print(gap_summary)
print(gap_distribution)
print(interval_summary)
print(intervals_by_order)
fwrite(gap_summary, file.path(out, "gap_summary.csv"))
fwrite(gap_distribution, file.path(out, "gap_distribution.csv"))
fwrite(interval_summary, file.path(out, "interval_summary.csv"))
fwrite(intervals_by_order, file.path(out, "intervals_by_order.csv"))

# 5. Overnight Fitbit total sleep time -------------------------------------

# The date summaries above do not depend on Fitbit or KSS records.
stopifnot(sleep_source %in% c("json", "csv", "none"))
schedule_file <- file.path(sleep_data, "sleep_datetime_log.csv")
run_sleep <- sleep_source != "none"

source_available <- switch(sleep_source,
                           json = dir.exists(file.path(sleep_data, "Fitbit")),
                           csv = file.exists(file.path(sleep_root, "output", "TST_dt.csv")),
                           none = FALSE
)

if (run_sleep && (!file.exists(schedule_file) || !source_available)) {
  warning("Sleep inputs unavailable. Skipping sleep estimates. Date summaries are unaffected.")
  run_sleep <- FALSE
}

if (run_sleep) {
  schedule <- fread(schedule_file, colClasses = "character")
  schedule <- schedule[PtID %in% sessions$PtID]
  schedule[, night := toupper(trimws(night))]
  schedule <- schedule[grepl("^(PRE-(SR|WR)-[1-5]|(SR|WR)-[1-7])$", night)]
  schedule[, condition := sub("-[1-7]$", "", sub("^PRE-", "", night))]
  schedule <- merge(schedule, sessions[, .(PtID, condition, session)],
                    by = c("PtID", "condition"))
  
  stopifnot(nrow(schedule) > 0L, !anyDuplicated(schedule, by = c("PtID", "night")))
  schedule[, date_start := as.IDate(date_start, format = "%d/%m/%Y")]
  schedule[, date_end := as.IDate(date_end, format = "%d/%m/%Y")]
  stopifnot(!anyNA(schedule$date_start), !anyNA(schedule$date_end))
  
  # Check the end dates against the final morning in the sleep log, if available.
  test_dates <- schedule[night %in% c("WR-7", "SR-7"), .(PtID, session, date_end)]
  check <- melt(intervals, id.vars = "PtID", measure.vars = c("first_test", "second_test"),
                variable.name = "session", value.name = "test_date")
  check[, session := sub("_test$", "", as.character(session))]
  check <- merge(check, test_dates, by = c("PtID", "session"), all.x = TRUE)
  mismatches <- check[is.na(date_end) | test_date != date_end]
  fwrite(mismatches, file.path(out, "date_discrepancies.csv"), na = "NA")
  if (nrow(mismatches)) {
    warning("Review date_discrepancies.csv before reporting the intervals.")
  }
  
  if (sleep_source == "csv") {
    
    # Reuse the nightly output before the old script calculated phase averages.
    tst <- fread(file.path(sleep_root, "output", "TST_dt.csv"),
                 select = c("PtID", "night", "TST.hrs"))
    setnames(tst, "TST.hrs", "tst_hours")
    tst[, night := toupper(trimws(night))]
    tst <- tst[PtID %in% sessions$PtID]
    stopifnot(!anyDuplicated(tst, by = c("PtID", "night")))
    
  } else {
    
    library(jsonlite)
    
    # Fitbit and the schedule contain local clock readings without UTC offsets.
    # Parse both on the same fixed clock to avoid dependence on the computer's zone.
    # Retain the original 20:00 to 10:00 search window unless a cutoff was corrected.
    windows <- copy(schedule)
    windows[is.na(corrected_start), corrected_start := ""]
    windows[is.na(corrected_end), corrected_end := ""]
    windows[, start_clock := fifelse(corrected_start == "", "20:00:00", corrected_start)]
    windows[, end_clock := fifelse(corrected_end == "", "10:00:00", corrected_end)]
    windows[grepl("^[0-9]{1,2}:[0-9]{2}$", start_clock), start_clock := paste0(start_clock, ":00")]
    windows[grepl("^[0-9]{1,2}:[0-9]{2}$", end_clock), end_clock := paste0(end_clock, ":00")]
    
    windows[, start_day := date_start]
    windows[as.integer(sub(":.*", "", start_clock)) < 6L, start_day := date_end]
    windows[, start := as.POSIXct(
      paste(start_day, start_clock), format = "%Y-%m-%d %H:%M:%S", tz = "UTC"
    )]
    windows[, end := as.POSIXct(
      paste(date_end, end_clock), format = "%Y-%m-%d %H:%M:%S", tz = "UTC"
    )]
    stopifnot(!anyNA(windows$start), !anyNA(windows$end), all(windows$end > windows$start))
    
    # Match by participant and night. Duplicate exports must not add sleep time.
    windows[, tst_hours := NA_real_]
    fitbit_dir <- file.path(sleep_data, "Fitbit")
    stopifnot(dir.exists(fitbit_dir))
    
    for (id in unique(windows$PtID)) {
      files <- list.files(file.path(fitbit_dir, id), pattern = "^sleep-.*\\.json$",
                          full.names = TRUE, ignore.case = TRUE)
      
      if (!length(files)) {
        warning("No Fitbit sleep export for ", id)
        next
      }
      
      segments <- list()
      
      for (json_file in files) {
        logs <- fromJSON(json_file, flatten = TRUE)
        if (!length(logs)) next
        if (!"levels.data" %in% names(logs)) stop("Missing levels.data in ", json_file)
        
        levels_data <- rbindlist(logs$levels.data, fill = TRUE)
        if (!nrow(levels_data)) next
        segments[[json_file]] <- levels_data[, .(dateTime, level, seconds)]
      }
      
      if (!length(segments)) next
      stages <- unique(rbindlist(segments))
      stages[, onset := as.numeric(as.POSIXct(
        dateTime, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"
      ))]
      stages[, offset := onset + as.numeric(seconds)]
      stopifnot(!anyNA(stages$onset), !anyNA(stages$offset), all(stages$offset > stages$onset))
      
      # Retain the sequential updating paper's stage definition for comparability.
      # This uses levels.data only. It does not substitute Fitbit's minutesAsleep.
      stages <- stages[!is.na(level) & !level %in% c("wake", "awake")]
      setorder(stages, onset, offset)
      
      for (i in which(windows$PtID == id)) {
        lo <- as.numeric(windows$start[i])
        hi <- as.numeric(windows$end[i])
        asleep <- stages[onset < hi & offset > lo]
        if (!nrow(asleep)) next
        
        # Clip to the overnight window and count overlapping seconds only once.
        starts <- pmax(asleep$onset, lo)
        ends <- pmin(asleep$offset, hi)
        previous_end <- shift(cummax(ends), fill = lo)
        seconds_asleep <- sum(pmax(0, ends - pmax(starts, previous_end)))
        windows[i, tst_hours := seconds_asleep / 3600]
      }
    }
    
    tst <- windows[, .(PtID, night, tst_hours)]
  }
  
  # 6. Check missing nights before averaging --------------------------------
  
  # Generate all expected nights, including nights absent from the schedule log.
  expected <- sessions[, .(
    night = c(paste0("PRE-", condition, "-", 1:5), paste0(condition, "-", 1:7))
  ), by = .(PtID, condition, session, first_condition)]
  
  nightly <- merge(expected, schedule[, .(PtID, night, date_end)],
                   by = c("PtID", "night"), all.x = TRUE)
  nightly <- merge(nightly, tst, by = c("PtID", "night"), all.x = TRUE)
  nightly[, phase := fifelse(startsWith(night, "PRE-"), "Wash-in", "Experimental")]
  nightly[, missing_reason := fcase(
    is.na(date_end), "Missing schedule",
    is.na(tst_hours), "No sleep data",
    tst_hours == 0, "Zero recorded hours",
    default = NA_character_
  )]
  
  nightly[!is.na(missing_reason), tst_hours := NA_real_]
  stopifnot(nrow(nightly) == 67L * 12L)
  stopifnot(all(nightly[!is.na(tst_hours), is.finite(tst_hours) & tst_hours > 0 & tst_hours <= 24]))
  
  missing_nights <- nightly[is.na(tst_hours)]
  print(missing_nights[, .N, by = .(condition, phase, missing_reason)])
  fwrite(nightly, file.path(out, "sleep_by_night.csv"), na = "NA")
  fwrite(missing_nights, file.path(out, "missing_nights.csv"), na = "NA")
  
  if (all(is.na(nightly$tst_hours))) stop("No matching Fitbit nights. Check the files and dates.")
  
  # 7. Give each participant equal weight within each condition ---------------
  
  participant_sleep <- nightly[, .(
    expected_nights = .N,
    valid_nights = sum(!is.na(tst_hours)),
    mean_hours = if (all(is.na(tst_hours))) NA_real_ else mean(tst_hours, na.rm = TRUE)
  ), by = .(PtID, condition, session, first_condition, phase)]
  
  if (any(participant_sleep$valid_nights == 0)) {
    warning("Some participants have no valid nights for a phase. Check the reported sample sizes.")
    print(participant_sleep[valid_nights == 0])
  }
  
  sleep_summary <- participant_sleep[, .(
    n = sum(!is.na(mean_hours)),
    missing_nights = sum(expected_nights - valid_nights),
    mean_hours = mean(mean_hours, na.rm = TRUE),
    sd_hours = sd(mean_hours, na.rm = TRUE)
  ), by = .(phase, condition)][order(phase, condition)]
  
  sleep_by_order <- participant_sleep[phase == "Experimental", .(
    n = sum(!is.na(mean_hours)),
    mean_hours = mean(mean_hours, na.rm = TRUE),
    sd_hours = sd(mean_hours, na.rm = TRUE)
  ), by = .(first_condition, session, condition)][order(first_condition, session)]
  
  print(sleep_summary)
  print(sleep_by_order)
  fwrite(participant_sleep, file.path(out, "sleep_by_participant.csv"), na = "NA")
  fwrite(sleep_summary, file.path(out, "sleep_summary.csv"), na = "NA")
  fwrite(sleep_by_order, file.path(out, "sleep_by_order.csv"), na = "NA")
}

# 8. Collect the aggregate results without IDs or dates ----------------------

summaries <- list(
  "Days off between protocols" = gap_summary,
  "Days between tests" = interval_summary,
  "Gap distribution by order" = gap_distribution,
  "Intervals by order" = intervals_by_order,
  "Coins by session" = coins_by_session,
  "Coins by condition" = coins_by_condition
)

if (all(file.exists(set_files))) {
  summaries[["Concealed cells"]] <- cells
  summaries[["Distribution of concealed cells"]] <- distribution
}

if (run_sleep) {
  summaries[["Sleep duration by phase"]] <- sleep_summary
  summaries[["Experimental sleep by order"]] <- sleep_by_order
}

sleep_label <- if (run_sleep) sleep_source else "Skipped"
report <- c("IIST | Reviewer 1, Comment 3", paste("Sleep source:", sleep_label))
for (section in names(summaries)) {
  tab <- as.data.frame(summaries[[section]])
  report <- c(report, "", section, capture.output(print(tab, row.names = FALSE, digits = 6)))
}

writeLines(report, file.path(out, "R1_C3_summary.txt"))
message("IIST descriptive statistics saved to ", out)
