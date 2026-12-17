library(tidyverse)

# load data sets
candy_master <- read_csv("data/candy_master.csv")
candy_lookup <- read_csv("data/candy_lookup.csv")

# one row for each Google search term in each category it belongs to
search_categories <- candy_master %>%
  # keep only candies with Google search data
  filter(in_trends) %>%
  # "M&M'S" and "Snickers" searches also cover Peanut M&Ms, Peanut butter M&M's, and Snickers Crisper, so I will drop these variants and give each search term only the original candy's categories
  filter(!name_candy_power %in% c("Peanut M&Ms", "Peanut butter M&M's", "Snickers Crisper")) %>%
  left_join(select(candy_lookup, candy_id, name_candy_trend), by = "candy_id") %>%
  # turns the 0/1 category columns into rows then keep the categories each candy belongs to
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

# Plot 2: Weekly search interest with holidays

trends <- read_csv("data/clean_candy_trends_batched.csv") %>%
  # one row per week for each search term
  pivot_longer(-week, names_to = "candy", values_to = "search") %>%
  # split the column name into candy and batch number (e.g., "Skittles_b6" -> "Skittles", "6")
  mutate(batch = str_extract(candy, "[0-9]+$"),
         candy = str_remove(candy, "_b[0-9]+$"))

# Butterfinger's 2017 average in batch 0, the scale every batch is matched to
butterfinger_base <- mean(trends$search[trends$candy == "Butterfinger" & trends$batch == "0"])

weekly <- trends %>%
  # rescale each batch so Butterfinger matches batch 0 (puts all batches on one scale)
  group_by(batch) %>%
  mutate(search = search * butterfinger_base / mean(search[candy == "Butterfinger"])) %>%
  ungroup() %>%
  # keep Butterfinger once (it's in every batch) and Milky Way once (it's in two)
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