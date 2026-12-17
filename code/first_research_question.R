# =============================================================================
# new_sugar_grams_vs_sugar_percent.R
# Research Question 1: Do FiveThirtyEight's sugar percentile and USDA's sugar
# in grams agree?
#
# PURPOSE: Check that our two data sources line up before drawing further
#          conclusions. Plots each candy's FiveThirtyEight sugar percentile
#          against its USDA sugar content (grams per 100 g), with a linear
#          trend line to show the overall relationship.
# READS:   data/candy_master.csv  (combined FiveThirtyEight + USDA + Trends table)
# OUTPUT:  a scatter plot (shown in the Plots pane, nothing is saved)
# RUN:     after candy_master.R, which creates data/candy_master.csv
# NOTE:    only the 29 candies with USDA nutrition data (in_nutrition = TRUE)
#          are plotted, one dot per candy.
# =============================================================================

library(tidyverse)

# Load in the dataset
candy_master <- read.csv("data/candy_master.csv")
candy_lookup <- read_csv("data/candy_lookup.csv")


#################################################################################################
# Create name for plot to look at 
sugar_compare <- candy_master %>%
  filter(in_nutrition, !is.na(sugar_g))

# Create scatterplot, create axes, make colors, along with making the trend line
ggplot(sugar_compare, aes(x = sugarpercent, y = sugar_g)) +
  geom_smooth(method = "lm", se = TRUE, color = "gray30", fill = "gray85") +
  geom_point(size = 3, color = "#7B4A2D") + # Points will be brown colors
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  labs(  # Headers, subheader, axes names, source names, captions
    title    = "Do FiveThirtyEight's sugar percentile and\nUSDA sugar content agree?",
    subtitle = paste0("Each dot is one candy (n = ", nrow(sugar_compare), ")"),
    x        = "FiveThirtyEight sugar percentile",
    y        = "USDA sugar (grams per 100 g)",
    caption  = "Sources: FiveThirtyEight Candy Power Ranking;\nUSDA FoodData Central (SR Legacy)"
  ) +
  theme_minimal(base_size = 13) + # Fix titles, make bold, fix the font size
  theme(
    plot.title    = element_text(size = 15, face = "bold"),
    plot.subtitle = element_text(size = 12),
    plot.caption  = element_text(size = 9, hjust = 0),
    plot.title.position = "plot"    # aligns the title with the plot's left edge
  )


