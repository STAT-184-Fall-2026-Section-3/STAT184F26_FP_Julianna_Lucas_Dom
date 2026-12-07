# =============================================================================
# 02_build_trends_table.R
# STAT 184 Final Project: Halloween candy vs. Google search interest (2017)
#
# What this script does
#   1. Stacks (binds) every saved Google Trends query from data/trends_raw/.
#   2. Rescales each candy against the anchor so all candies share one scale:
#        rel_interest = 100 * candy score / anchor's 2017 average (same query)
#      So rel_interest = 100 means "as searched as 'mechanical keyboard' was,
#      on average, in 2017"; 200 means twice as much.
#   3. Summarizes each candy to one row and joins it to FiveThirtyEight's
#      candy-data.csv using the crosswalk.
#
# Output (both in data/)
#   trends_weekly_2017.csv   one row per candy per week  (line charts, heatmap)
#   candy_trends_2017.csv    one row per candy           (scatterplots, boxplots)
#
# Run 01_get_google_trends.R first. This script makes no requests to Google,
# so it can be rerun as often as you like.
# =============================================================================

library(dplyr)
library(readr)
library(purrr)
library(lubridate)

RAW_DIR <- "data/trends_raw"

# ---- 1. Bind all saved queries ----------------------------------------------
raw_files <- list.files(RAW_DIR, pattern = "\\.csv$", full.names = TRUE)
stopifnot("No saved queries found. Run 01_get_google_trends.R first." = length(raw_files) > 0)

trends_raw <- map(raw_files, \(f) read_csv(f, show_col_types = FALSE)) |>
  bind_rows()

message("Read ", length(raw_files), " queries (", nrow(trends_raw), " rows).")


# ---- 2. Rescale every candy against the anchor ------------------------------
anchor_avg <- trends_raw |>
  filter(role == "anchor") |>
  group_by(query_keyword) |>
  summarise(anchor_avg = mean(hits), .groups = "drop")

# Queries where the anchor never registered can't be rescaled
bad_anchor <- anchor_avg |> filter(anchor_avg == 0)
if (nrow(bad_anchor) > 0) {
  warning("Anchor was 0 all year in these queries, so they are dropped: ",
          paste(bad_anchor$query_keyword, collapse = ", "))
}

crosswalk <- read_csv("data/trends_crosswalk.csv", show_col_types = FALSE) |>
  select(competitorname, keyword)

trends_weekly <- trends_raw |>
  filter(role == "candy") |>
  inner_join(anchor_avg |> filter(anchor_avg > 0), by = "query_keyword") |>
  mutate(rel_interest = 100 * hits / anchor_avg) |>
  left_join(crosswalk, by = c("query_keyword" = "keyword")) |>
  select(competitorname, keyword = query_keyword, date,
         raw_hits = hits, anchor_avg, rel_interest) |>
  arrange(competitorname, date)


# ---- 3. One row per candy ---------------------------------------------------
trends_summary <- trends_weekly |>
  group_by(competitorname, keyword) |>
  summarise(
    mean_interest   = mean(rel_interest),                       # main measure
    median_interest = median(rel_interest),
    peak_interest   = max(rel_interest),
    peak_week       = date[which.max(rel_interest)],
    oct_interest    = mean(rel_interest[month(date) == 10]),
    rest_interest   = mean(rel_interest[month(date) != 10]),
    halloween_spike = oct_interest / rest_interest,             # > 1 = searched more in October
    weeks_zero      = sum(raw_hits == 0),                       # many zeros = low search volume
    .groups = "drop"
  ) |>
  mutate(halloween_spike = if_else(is.finite(halloween_spike), halloween_spike, NA_real_))


# ---- 4. Join to the FiveThirtyEight candy data ------------------------------
candy_url <- "https://raw.githubusercontent.com/fivethirtyeight/data/master/candy-power-ranking/candy-data.csv"
candy_file <- if (file.exists("data/candy-data.csv")) "data/candy-data.csv" else candy_url
candy <- read_csv(candy_file, show_col_types = FALSE)

candy_trends <- candy |>
  inner_join(trends_summary, by = "competitorname") |>
  arrange(desc(mean_interest))

# Quick checks to report in the write-up
missing <- anti_join(candy, trends_summary, by = "competitorname")
message(nrow(candy_trends), " candies have both candy data and search data.")
message(nrow(missing), " candies have no search data: ",
        paste(missing$competitorname, collapse = ", "))


# ---- 5. Save ----------------------------------------------------------------
write_csv(trends_weekly, "data/trends_weekly_2017.csv")
write_csv(candy_trends,  "data/candy_trends_2017.csv")
message("Saved data/trends_weekly_2017.csv and data/candy_trends_2017.csv")
