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

#################################################################################################
#Research Question 3:
#################################################################################################
nutrition <- candy_master %>% filter(in_nutrition)

# Correlation tests between each nutrient and win percentage
# (r = strength and direction of the linear relationship, p = how likely a
# relationship this strong is if there were no real relationship)
sugar_test  <- cor.test(nutrition$sugar_g, nutrition$winpercent)
fat_test    <- cor.test(nutrition$fat_g, nutrition$winpercent)
sodium_test <- cor.test(nutrition$sodium_mg, nutrition$winpercent)

# Plot 1 Sugar vs. win percentage

sugar_plot <- ggplot(nutrition, aes(x = sugar_g, y = winpercent)) +
  # linear trend line
  geom_smooth(method = "lm", formula = y ~ x, color = "gray30", fill = "gray85") +
  geom_point(color = "#7B4A2D", size = 2.5, alpha = 0.8) +
  labs(
    title = "No Relationship Between Sugar Content and Win Percentage",
    # Subtitle has r, the p-value, and the number of candies
    subtitle = paste0("r = ", round(sugar_test$estimate, 2), ", p = ", round(sugar_test$p.value, 3),
                      " (", nrow(nutrition), " candies)"),
    x = "Sugar (g per 100 g)",
    y = "Win percentage",
    caption = "Sources: FiveThirtyEight Candy Power Ranking; USDA FoodData Central"
  ) +
  # background theme and title
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))
print(sugar_plot)

# Plot 2 Fat vs. win percentage

fat_plot <- ggplot(nutrition, aes(x = fat_g, y = winpercent)) +
  # linear trend line
  geom_smooth(method = "lm", formula = y ~ x, color = "gray30", fill = "gray85") +
  geom_point(color = "#7B4A2D", size = 2.5, alpha = 0.8) +
  labs(
    title = "Higher Fat Content Is Linked to Higher Win Percentage",
    # Subtitle has r, the p-value, and the number of candies
    subtitle = paste0("r = ", round(fat_test$estimate, 2), ", p = ", round(fat_test$p.value, 3),
                      " (", nrow(nutrition), " candies)"),
    x = "Fat (g per 100 g)",
    y = "Win percentage",
    caption = "Sources: FiveThirtyEight Candy Power Ranking; USDA FoodData Central"
  ) +
  # background theme and title
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))
print(fat_plot)

# Plot 3 Sodium vs. win percentage

sodium_plot <- ggplot(nutrition, aes(x = sodium_mg, y = winpercent)) +
  # linear trend line
  geom_smooth(method = "lm", formula = y ~ x, color = "gray30", fill = "gray85") +
  geom_point(color = "#7B4A2D", size = 2.5, alpha = 0.8) +
  labs(
    title = "Weak Relationship Between Sodium Content and Win Percentage",
    # Subtitle has r, the p-value, and the number of candies
    subtitle = paste0("r = ", round(sodium_test$estimate, 2), ", p = ", round(sodium_test$p.value, 3),
                      " (", nrow(nutrition), " candies)"),
    x = "Sodium (mg per 100 g)",
    y = "Win percentage",
    caption = "Sources: FiveThirtyEight Candy Power Ranking; USDA FoodData Central"
  ) +
  # background theme and title.
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))
print(sodium_plot)


#################################################################################################
#Research Question 4:
#################################################################################################