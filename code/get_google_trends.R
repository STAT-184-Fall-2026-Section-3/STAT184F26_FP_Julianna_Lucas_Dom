# =============================================================================
# 01_get_google_trends.R
# STAT 184 Final Project: Halloween candy vs. Google search interest (2017)
#
# What this script does
#   For every candy in data/trends_crosswalk.csv, it asks Google Trends for
#   weekly US search interest in 2017, comparing the candy with ONE anchor term
#   ("mechanical keyboard"). Each query is saved to its own CSV in
#   data/trends_raw/, so the scrape can be stopped and restarted safely:
#   candies that are already saved are skipped.
#
# Why an anchor?
#   Google Trends scores (0-100) are relative to the terms in the same query,
#   and a query can hold at most 5 terms. Putting the same anchor in every
#   query puts all candies on one shared scale (see 02_build_trends_table.R).
#
# How to run
#   1. Open the project in RStudio (working directory = repo folder).
#   2. Run section 1 (setup), then section 2 (anchor check) once.
#   3. Run section 3 (the loop). About 80 queries x ~20 s = roughly 30 minutes.
#      If Google returns "429 Too Many Requests", just wait 15-30 minutes and
#      run section 3 again: it picks up where it left off.
# =============================================================================


# ---- 1. Setup ---------------------------------------------------------------
# install.packages(c("gtrendsR", "dplyr", "readr", "purrr", "stringr"))
library(gtrendsR)
library(dplyr)
library(readr)
library(purrr)
library(stringr)

ANCHOR   <- "mechanical keyboard"     # same term in every query
GEO      <- "US"                      # United States only
TIMESPAN <- "2017-01-01 2017-12-31"   # matches the year of the candy data
PAUSE    <- 20                        # seconds to wait between queries
RAW_DIR  <- "data/trends_raw"         # one CSV per candy is saved here

dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)

crosswalk <- read_csv("data/trends_crosswalk.csv", show_col_types = FALSE) |>
  filter(include)                     # drops the coins and excluded names

message(nrow(crosswalk), " candies to look up.")


# ---- Helper functions -------------------------------------------------------

# Turn a search term into a safe file name, e.g. "Reese's Pieces" -> "reese_s_pieces"
slugify <- function(x) {
  x |> str_to_lower() |> str_replace_all("[^a-z0-9]+", "_") |> str_remove_all("^_|_$")
}

# Google reports tiny values as "<1"; turn every score into a number
clean_hits <- function(h) {
  h <- as.character(h)
  as.numeric(if_else(h == "<1", "0.5", h))
}

# Ask Google Trends about one candy (plus the anchor) and tidy the result
query_trends <- function(kw) {
  res <- gtrends(keyword = c(ANCHOR, kw), geo = GEO,
                 time = TIMESPAN, onlyInterest = TRUE)
  iot <- res$interest_over_time

  if (is.null(iot) || nrow(iot) == 0) {
    stop("Google returned no data for '", kw, "'")
  }

  iot |>
    transmute(
      query_keyword = kw,                       # which query this came from
      term          = as.character(keyword),    # anchor or candy
      role          = if_else(term == ANCHOR, "anchor", "candy"),
      date          = as.Date(date),
      hits          = clean_hits(hits)
    )
}

# Fetch one candy, retrying with longer waits if Google says "slow down"
fetch_and_save <- function(keyword, max_tries = 4) {
  out_file <- file.path(RAW_DIR, paste0(slugify(keyword), ".csv"))

  if (file.exists(out_file)) {
    message("  skip (already saved): ", keyword)
    return(invisible("skipped"))
  }

  for (attempt in seq_len(max_tries)) {
    result <- tryCatch(query_trends(keyword), error = function(e) e)

    if (!inherits(result, "error")) {
      write_csv(result, out_file)
      message("  saved: ", keyword)
      Sys.sleep(PAUSE)
      return(invisible("saved"))
    }

    wait <- 60 * 2^(attempt - 1)      # 1, 2, 4, 8 minutes
    message("  attempt ", attempt, " failed for '", keyword, "': ",
            conditionMessage(result))
    if (attempt < max_tries) {
      message("  waiting ", wait / 60, " min before retrying...")
      Sys.sleep(wait)
    }
  }

  message("  GAVE UP on: ", keyword, " (rerun this section later)")
  invisible("failed")
}


# ---- 2. Anchor check (run once before the big loop) -------------------------
# The anchor should land somewhere between a very popular candy and a niche one.
# If the anchor's average is close to 0 or close to 100 here, pick a different
# anchor (e.g., "Milky Way bar") and change ANCHOR above.
check_anchor <- function(test_terms = c("Reese's Peanut Butter Cups", "Sugar Babies")) {
  gtrends(keyword = c(ANCHOR, test_terms), geo = GEO,
          time = TIMESPAN, onlyInterest = TRUE)$interest_over_time |>
    mutate(hits = clean_hits(hits)) |>
    group_by(keyword) |>
    summarise(avg_2017 = round(mean(hits), 1), peak = max(hits), .groups = "drop") |>
    arrange(desc(avg_2017))
}
# check_anchor()


# ---- 3. The loop: one query per candy ---------------------------------------
status <- map_chr(crosswalk$keyword, fetch_and_save)

message("\nDone. Saved: ", sum(status == "saved"),
        " | Skipped (already had): ", sum(status == "skipped"),
        " | Failed: ", sum(status == "failed"))

if (any(status == "failed")) {
  message("Failed candies: ",
          paste(crosswalk$keyword[status == "failed"], collapse = ", "),
          "\nWait a while and run section 3 again.")
}
