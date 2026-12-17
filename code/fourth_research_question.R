library(tidyverse)

#| label: fig-search-by-category
# =============================================================================
# Research Question 4: Which categories get the most Google searches, and
# which spike around certain holidays?
# Visualization 7: Search Interest by Category
#
# PURPOSE: Compare how much each candy category is searched on Google. Builds
#          a table with one row for each search term in each category it
#          belongs to, then draws a box plot of average 2017 search interest
#          by category.
# READS:   data/candy_master.csv  (combined FiveThirtyEight + USDA + Trends table)
#          data/candy_lookup.csv  (which Google search term each candy used)
# OUTPUT:  a box plot (shown in the Plots pane, nothing is saved) and the
#          search_categories table, which Visualization 8 also uses
# RUN:     after candy_master.R, which creates data/candy_master.csv
# NOTE:    covers the 38 search terms with Google Trends data (in_trends = TRUE).
#          Peanut M&Ms, Peanut butter M&M's, and Snickers Crisper are dropped
#          so shared search terms only get the original candy's categories.
# =============================================================================

# load data sets
candy_master <- read_csv("data/candy_master.csv")
candy_lookup <- read_csv("data/candy_lookup.csv")

# one row for each Google search term in each category it belongs to
search_categories <- candy_master %>%
  # keep only candies with Google search data
  filter(in_trends) %>%
  # There ar multiple variants so it will only go by the original candy's categories
  filter(!name_candy_power %in% c("Peanut M&Ms", "Peanut butter M&M's", "Snickers Crisper")) %>%
  left_join(select(candy_lookup, candy_id, name_candy_trend), by = "candy_id") %>%
  # turns the 0/1 category s into rows then keep the categories each candy belongs 
  pivot_longer(c(chocolate, fruity, peanutyalmondy, caramel, nougat, crispedricewafer),
               names_to = "category") %>%
  filter(value == 1) %>%
  # count a search term shared by several candies only once per category
  distinct(name_candy_trend, category, avg_search_interest) %>%
  # readable category names for the plots
  mutate(category = recode(category,
                           chocolate = "Chocolate",
                           fruity = "Fruity",
                           peanutyalmondy = "Peanut/Almond",
                           caramel = "Caramel",
                           nougat = "Nougat",
                           crispedricewafer = "Crisped Rice/Wafer"))

# Plot 1: Search interest by category

category_plot <- ggplot(search_categories,
                        aes(x = avg_search_interest, y = reorder(category, avg_search_interest, FUN = median))) +
  # box shows the middle half of each category, the line inside is the median,
  # and dots are unusually high or low candies (like M&M'S)
  geom_boxplot(fill = "#E8D5C4", color = "#7B4A2D") +
  labs(
    title = "Peanut/Almond Candies Have the Highest Search Interest",
    subtitle = "Average 2017 Google search interest by category (38 search terms)",
    x = "Average search interest",
    y = NULL,
    caption = "Sources: FiveThirtyEight Candy Power Ranking; Google Trends"
  ) +
  # background and title
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))
print(category_plot)

#| label: fig-weekly-search-holidays

# =============================================================================
# Research Question 4: Which categories get the most Google searches, and
# which spike around certain holidays?
# Visualization 8: Weekly Search Interest Around Holidays
#
# PURPOSE: Show how search interest for each category changes week by week in
#          2017 and whether it spikes around holidays. Rescales each batch of
#          Google Trends data using Butterfinger so all candies share one
#          scale, then plots the median search interest for each category
#          every week, with dashed lines on major holidays.
# READS:   data/clean_candy_trends_batched.csv  (weekly 2017 Google Trends
#          scores, one column per candy per batch)
#          the search_categories table made in the Visualization 7 chunk
# OUTPUT:  a line chart (shown in the Plots pane, nothing is saved)
# RUN:     after the Visualization 7 chunk
# NOTE:    Butterfinger was the reference term in every batch, so it is kept
#          only once (batch 0). Holidays marked: Valentine's Day, Easter,
#          Halloween, and Christmas.
# =============================================================================

# Plot 2: Weekly search interest with holidays

trends <- read_csv("data/clean_candy_trends_batched.csv") %>%
  # one row per week for each search term
  pivot_longer(-week, names_to = "candy", values_to = "search") %>%
  # split the column name into candy and batch number 
  mutate(batch = str_extract(candy, "[0-9]+$"),
         candy = str_remove(candy, "_b[0-9]+$"))

# Butterfinger's 2017 average in batch 0, the scale every batch is matched to
butterfinger_base <- mean(trends$search[trends$candy == "Butterfinger" & trends$batch == "0"])

weekly <- trends %>%
  # rescale each batch so Butterfinger matches batch 0 
  group_by(batch) %>%
  mutate(search = search * butterfinger_base / mean(search[candy == "Butterfinger"])) %>%
  ungroup() %>%
  # keep Butterfinger once 
  filter(candy != "Butterfinger" | batch == "0") %>%
  distinct(week, candy, search) %>%
  # attach each search term's categories
  inner_join(select(search_categories, name_candy_trend, category),
             by = c("candy" = "name_candy_trend"), relationship = "many-to-many") %>%
  # median search interest for each category in each week
  group_by(week, category) %>%
  summarise(search = median(search), .groups = "drop")

weekly_plot <- ggplot(weekly, aes(x = week, y = search, color = category)) +
  # dashed lines for Valentine's Day, Easter, Halloween, and Christmas
  geom_vline(xintercept = as.Date(c("2017-02-14", "2017-04-16", "2017-10-31", "2017-12-25")),
             linetype = "dashed", color = "gray60") +
  # one line per category
  geom_line(linewidth = 0.9) +
  scale_color_brewer(palette = "Dark2") +
  # one tick per month
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  labs(
    title = "Search Interest Peaks at Halloween for Every Category",
    subtitle = "Weekly 2017 Google search interest, rescaled (dashed lines: Valentine's Day, Easter, Halloween, Christmas)",
    x = NULL,
    y = "Median search interest (rescaled)",
    color = "Category",
    caption = "Sources: FiveThirtyEight Candy Power Ranking; Google Trends"
  ) +
  # background, title, and legend below the plot
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")
print(weekly_plot)
