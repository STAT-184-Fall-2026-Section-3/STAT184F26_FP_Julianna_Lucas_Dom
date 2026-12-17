# ~ VISUALZIATIONS FOR RESEARCH QUESTION 2 ~

# =============================================================================
# second_research_question.R
# Research Question 2: Which candies and categories have the highest sugar levels per 100 # grams?
#
# PURPOSE: The purpose of these visualizations is to identify which candies and flavor 
# categories contain the most sugar per 100 grams. 
# READS:   data/candy_master.csv  (combined FiveThirtyEight + USDA + Trends table)
# OUTPUT:  two bar charts (shown in the Plots pane)
# RUN:     whenever, pulls data from a google sheet (the google sheet is the candy_master)
# NOTE:    only the 29 candies with USDA nutrition data are used.
# =============================================================================

library(tidyverse)
library(googlesheets4)
library(knitr)
library(kableExtra)

# Read data
candy <- read_sheet("https://docs.google.com/spreadsheets/d/1RhuJ7v4sIu1QwRkXKOGQrQFKpynSOOBjViXFe0BVmTI/edit?gid=0#gid=0")

# Turn sugar_g into numbers 
candy <- mutate(candy, sugar_g = as.numeric(sugar_g))

#  Keep only candies that have a sugar amount in grams
candy <- filter(candy, !is.na(sugar_g))

# Give each candy one row for each of its categories
candy_long <- pivot_longer(candy, cols = c(chocolate, fruity, peanutyalmondy, caramel, nougat, crispedricewafer), names_to = "category")

# Keep only the categories each candy has (1 = yes)
candy_long <- filter(candy_long, value == 1)

# Chart 1: Sugar for each candy
ggplot(candy_long, aes(x = reorder(name_candy_power, -sugar_g), y = sugar_g, fill = category)) +
  geom_col(position = "dodge") +
  labs(x = "Candy", y = "Sugar (grams per 100g)") +
  theme(axis.text.x = element_text(angle = 90))

# Find the average sugar for each category
category_groups <- group_by(candy_long, category)
category_avg <- summarise(category_groups, avg_sugar = mean(sugar_g))

# Chart 2: Average sugar for each category
ggplot(category_avg, aes(x = category, y = avg_sugar, fill = category)) +
  geom_col() +
  labs(x = "Category", y = "Average Sugar (grams per 100g)")
