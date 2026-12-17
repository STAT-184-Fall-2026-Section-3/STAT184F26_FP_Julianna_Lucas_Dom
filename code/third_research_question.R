library(tidyverse)

# Load in the dataset
candy_master <- read.csv("data/candy_master.csv")
candy_lookup <- read_csv("data/candy_lookup.csv")


nutrition <- candy_master %>% filter(in_nutrition)

# correlation tests between each nutrient and win percentage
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


