# =============================================================================
# usda_candy_nutrition.R
# Builds one nutrition table for every USDA candy (one row per candy,
# candy name = primary key) from three USDA FoodData Central files:
#   food.csv           which food each fdc_id is
#   nutrient.csv       which nutrient each nutrient_id is
#   food_nutrient.csv  how much of each nutrient each food has
# All amounts are per 100 g.
# =============================================================================

# Download the libraries for data wrangling
library(dplyr)
library(tidyr)
library(janitor)

# ---- 1. Read the USDA files ----
food          <- read.csv("data/food.csv")
nutrient      <- read.csv("data/nutrient.csv")
food_nutrient <- read.csv("data/food_nutrient.csv")

# ---- 2. Keep only candies, with a clean candy name corresponding with the other candy.data-csv----
# "Candies, MARS SNACKFOOD US, SNICKERS Bar" -> "SNICKERS Bar"
usda_candies <- food %>%
  filter(startsWith(description, "Candies,")) %>%
  mutate(
    candy_name = sub("^Candies, ", "", description),
    candy_name = sub("^(MARS SNACKFOOD US|NESTLE|HERSHEY'S|HERSHEYS|HERSHEY|M&M MARS), ?",
                     "", candy_name)
  ) %>%
  select(candy_name, fdc_id, usda_description = description)

# ---- 3. Nutrients to keep ----
nutrients_wanted <- c(
  1008,   # Energy (kcal)
  2000,   # Sugars, total (g)
  1004,   # Total fat (g)
  1258,   # Saturated fat (g)
  1093,   # Sodium (mg)
  1003,   # Protein (g)
  1005    # Carbohydrate (g)
)

# ---- 4. Join the three tables (one row per candy per nutrient) ----
candy_nutrients_long <- food_nutrient %>%
  filter(nutrient_id %in% nutrients_wanted) %>%
  inner_join(usda_candies, by = "fdc_id") %>%
  left_join(nutrient %>% select(id, name, unit_name),
            by = c("nutrient_id" = "id")) %>%
  mutate(nutrient = paste(name, unit_name)) %>%
  select(candy_name, fdc_id, usda_description, nutrient, amount)

# ---- 5. Reshape to one row per candy ----
usda_candy_nutrition <- candy_nutrients_long %>%
  pivot_wider(names_from = nutrient, values_from = amount,
              values_fn = mean) %>%   # if a nutrient is listed twice, average it
  clean_names() %>%

  rename(
    calories_kcal = energy_kcal,
    sugar_g       = sugars_total_g,
    fat_g         = total_lipid_fat_g,
    sat_fat_g     = fatty_acids_total_saturated_g,
    sodium_mg     = sodium_na_mg,
    carbs_g       = carbohydrate_by_difference_g
  ) %>%
  select(candy_name, fdc_id, usda_description, calories_kcal, sugar_g,
         fat_g, sat_fat_g, sodium_mg, protein_g, carbs_g) %>%
  arrange(candy_name)

# ---- 6. Check the primary key ----
dupes <- usda_candy_nutrition %>% count(candy_name) %>% filter(n > 1)
if (nrow(dupes) > 0) {
  warning("These candy names appear more than once: ",
          paste(dupes$candy_name, collapse = ", "))
}

# ---- 7. Save the table created, put in data folder ----
write.csv(usda_candy_nutrition, "data/usda_candy_nutrition_100g.csv", row.names = FALSE)
