# =============================================================================
# build_trends_table.R  (step 2 of 2: cleans the Google Trends data)
# STAT 184 Final Project: Halloween candy vs. Google search interest (2017)
#
# What this script does
#   Cleans the raw Google Trends data collected by get_google_trends.R.
#   (It does NOT touch the FiveThirtyEight candy data; that's a separate step.)
#
#   1. Stacks (binds) every saved query from data/trends_raw/ into one table.
#   2. Rescales each candy against the anchor so all candies share one scale:
#        rel_interest = 100 * candy score / anchor's 2017 average (same query)
#      rel_interest = 100 means "as searched as 'mechanical keyboard' was, on
#      average, in 2017"; 200 means twice as much.
#   3. Summarizes each candy into one row.
#
# Output (both in data/)
#   trends_weekly_2017.csv    one row per candy per week
#   trends_summary_2017.csv   one row per candy
#
# This script makes no requests to Google, so it can be rerun anytime.
# =============================================================================

library(dplyr)

RAW_DIR <- "data/trends_raw"


# ---- 1. Bind all saved queries ----------------------------------------------
raw_files <- list.files(RAW_DIR, pattern = "\\.csv$", full.names = TRUE)
if (length(raw_files) == 0) stop("No saved queries found. Run get_google_trends.R first.")

all_queries <- list()                          # empty list to fill in
for (i in seq_along(raw_files)) {
  all_queries[[i]] <- read.csv(raw_files[i])
}

trends_raw <- bind_rows(all_queries) %>%
  mutate(date = as.Date(date))

message("Read ", length(raw_files), " queries (", nrow(trends_raw), " rows).")


# ---- 2. Rescale every candy against the anchor ------------------------------
# Anchor's average score for 2017, separately for each query
anchor_avg <- trends_raw %>%
  filter(role == "anchor") %>%
  group_by(query_keyword) %>%
  summarise(anchor_avg = mean(hits), .groups = "drop")

# A query where the anchor was 0 all year can't be rescaled
bad_anchor <- anchor_avg %>% filter(anchor_avg == 0)
if (nrow(bad_anchor) > 0) {
  warning("Anchor was 0 all year in these queries, so they are dropped: ",
          paste(bad_anchor$query_keyword, collapse = ", "))
}

trends_weekly <- trends_raw %>%
  filter(role == "candy") %>%
  left_join(anchor_avg, by = "query_keyword") %>%     # attach each query's anchor average
  filter(anchor_avg > 0) %>%
  mutate(rel_interest = 100 * hits / anchor_avg) %>%
  select(keyword = query_keyword, date,
         raw_hits = hits, anchor_avg, rel_interest) %>%
  arrange(keyword, date)


# ---- 3. One row per candy ---------------------------------------------------
trends_summary <- trends_weekly %>%
  mutate(month = as.integer(format(date, "%m"))) %>%   # 1 = Jan ... 10 = Oct
  group_by(keyword) %>%
  summarise(
    mean_interest   = mean(rel_interest),                       # main measure
    median_interest = median(rel_interest),
    peak_interest   = max(rel_interest),
    peak_week       = date[which.max(rel_interest)],
    oct_interest    = mean(rel_interest[month == 10]),
    rest_interest   = mean(rel_interest[month != 10]),
    weeks_zero      = sum(raw_hits == 0),                       # many zeros = low search volume
    .groups = "drop"
  ) %>%
  mutate(
    halloween_spike = oct_interest / rest_interest,            # > 1 = searched more in October
    halloween_spike = if_else(is.finite(halloween_spike), halloween_spike, NA_real_)
  ) %>%
  arrange(desc(mean_interest))


# ---- 4. Quick checks --------------------------------------------------------
message(nrow(trends_summary), " candies cleaned, ",
        n_distinct(trends_weekly$date), " weeks each.")

low_volume <- trends_summary %>% filter(weeks_zero > 26)
if (nrow(low_volume) > 0) {
  message("Low search volume (0 in more than half the weeks): ",
          paste(low_volume$keyword, collapse = ", "))
}


# ---- 5. Save ----------------------------------------------------------------
write.csv(trends_weekly,  "data/trends_weekly_2017.csv",  row.names = FALSE)
write.csv(trends_summary, "data/trends_summary_2017.csv", row.names = FALSE)
message("Saved data/trends_weekly_2017.csv and data/trends_summary_2017.csv")
