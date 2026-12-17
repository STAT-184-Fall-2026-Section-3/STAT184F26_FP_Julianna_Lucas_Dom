# =============================================================
# candy_master.R  (step 3 of 3, run after clean_candy_power and clean_candy_nutrition)
# PURPOSE: join FiveThirtyEight, USDA, and Google Trends data into one table
# READS:   data/candy_clean.csv, data/usda_candy_nutrition_100g.csv,
#          data/clean_candy_trends_batched.csv
# WRITES:  data/candy_master.csv, data/candy_lookup.csv
# =============================================================

library(tidyverse)
library(janitor)

candy_power <- read_csv("data/candy_clean.csv")
candy_nutrition <- read_csv("data/usda_candy_nutrition_100g.csv")
candy_trends <- read_csv("data/clean_candy_trends_batched.csv")


# candy_clean has one row per candy per attribute: flip back to one row per candy
candy_power_wide <- candy_power %>%
  mutate(has = 1) %>%
  pivot_wider(names_from = type, values_from = has, values_fill = 0)

nrow(candy_power_wide)   # should be 83


# pivot longer
candy_trends_long <- candy_trends %>%
  pivot_longer(
    cols = -1,
    names_sep = "_b",
    names_to = c("candy", "batch"),
    names_transform = c(batch = as.integer),
    values_to = "search_interest"
  )

# start from every candy_power candy and make an ID
lookup <- candy_power %>%
  distinct(name_candy_power = competitorname) %>%
  mutate(candy_id = make_clean_names(str_replace_all(name_candy_power, "&", " and "), use_make_names = FALSE))

# grab names in the trends dataset
trends_names <- candy_trends_long %>%
  distinct(name_candy_trend = candy)

#clean candy trends names 
trends_names <- candy_trends_long %>%
  distinct(name_candy_trend = candy) %>%
  mutate(candy_id = make_clean_names(str_replace_all(name_candy_trend, "&", " and "), use_make_names = FALSE))

# compare spellings
print(trends_names, n = Inf)
print(lookup, n = Inf)

# fix the IDs that are spelled differently
trends_names <- trends_names %>%
  mutate(candy_id = replace_values(candy_id,
                                   "100_grand_bar" ~ "100_grand",
                                   "airheads"      ~ "air_heads",
                                   "butterfinger"  ~ "nestle_butterfinger",
                                   "crunch"        ~ "nestle_crunch"
  ))


# searches that cover several candy_power versions
multi_matches <- tribble(
  ~name_candy_trend, ~candy_id,
  "Tootsie Roll", "tootsie_roll_juniors",
  "Tootsie Roll", "tootsie_roll_midgies",
  "Tootsie Roll",  "tootsie_roll_snack_bars",
  "Skittles", "skittles_original",
  "Skittles", "skittles_wildberry",
  "M&M'S", "m_and_ms",
  "M&M'S", "peanut_m_and_ms",
  "M&M'S", "peanut_butter_m_and_ms",
  "Sour Patch Kids", "sour_patch_kids",
  "Sour Patch Kids", "sour_patch_tricksters",
  "Milky Way", "milky_way",
  "Milky Way", "milky_way_midnight",
  "Milky Way", "milky_way_simply_caramel",
  "Snickers", "snickers",
  "Snickers", "snickers_crisper",
  "Reese's peanut butter cup", "reeses_peanut_butter_cup",
  "Reese's peanut butter cup", "reeses_miniatures",
  "Lemonhead", "lemonhead",
  "Lemonhead","chewey_lemonhead_fruit_mix"
)


trends_names <- trends_names %>%
  filter(!name_candy_trend %in% multi_matches$name_candy_trend) %>%
  bind_rows(multi_matches)

# join trends names onto the lookup
lookup <- lookup %>%
  left_join(trends_names, by = "candy_id")

# checks 49, 0 rows
sum(!is.na(lookup$name_candy_trend))


#clean the candy nutrition names
names_candy_nutrition <- candy_nutrition %>%
  distinct(name_candy_nutrition = candy_name, fdc_id) %>%
  mutate(candy_id = make_clean_names(str_replace_all(name_candy_nutrition, "&", " and "), use_make_names = FALSE))

#check for differences in spelling
print(names_candy_nutrition, n = Inf)

#match the spelling differences
names_candy_nutrition <- names_candy_nutrition %>%
  mutate(candy_id = replace_values(candy_id,
                                   "100_grand_bar" ~ "100_grand",
                                   "3_musketeers_bar" ~ "3_musketeers",
                                   "almond_joy_candy_bar" ~ "almond_joy",
                                   "baby_ruth_bar" ~ "baby_ruth",
                                   "butterfinger_bar" ~ "nestle_butterfinger",
                                   "crunch_bar_and_dessert_topping" ~ "nestle_crunch",
                                   "kit_kat_wafer_bar"  ~ "kit_kat",
                                   "krackel_chocolate_bar" ~ "hersheys_krackel",
                                   "m_and_ms_milk_chocolate_candies"  ~ "m_and_ms",
                                   "m_and_ms_peanut_chocolate_candies" ~ "peanut_m_and_ms",
                                   "m_and_ms_peanut_butter_chocolate_candies" ~ "peanut_butter_m_and_ms",
                                   "milky_way_bar"  ~ "milky_way",
                                   "milky_way_midnight_bar" ~ "milky_way_midnight",
                                   "mounds_candy_bar"  ~ "mounds",
                                   "mr_goodbar_chocolate_bar"  ~ "mr_good_bar",
                                   "payday_bar" ~ "payday",
                                   "reeses_pieces_candy" ~ "reeses_pieces",
                                   "reeses_peanut_butter_cups" ~ "reeses_peanut_butter_cup",
                                   "rolo_caramels_in_milk_chocolate" ~ "rolo",
                                   "skittles_original_bite_size_candies" ~ "skittles_original",
                                   "skittles_wild_berry_bite_size_candies" ~ "skittles_wildberry",
                                   "snickers_bar" ~ "snickers",
                                   "special_dark_chocolate_bar" ~ "hersheys_special_dark",
                                   "starburst_fruit_chews,original_fruits" ~ "starburst",
                                   "tootsie_roll,chocolate-flavor_roll"  ~ "tootsie_roll_midgies",
                                   "twix_caramel_cookie_bars"  ~ "twix",
                                   "twizzlers_strawberry_twists_candy" ~ "twizzlers"
  ))

#some of the candies are the same type just different size variant
size_variants <- names_candy_nutrition %>%
  filter(candy_id %in% c("reeses_peanut_butter_cup", "tootsie_roll_midgies")) %>%
  mutate(candy_id = replace_values(candy_id,
                                   "reeses_peanut_butter_cup" ~ "reeses_miniatures",
                                   "tootsie_roll_midgies" ~ "tootsie_roll_juniors"
  ))

names_candy_nutrition <- bind_rows(names_candy_nutrition, size_variants)

# join nutrition names onto the lookup
lookup <- lookup %>%
  left_join(names_candy_nutrition, by = "candy_id")

# checks 29 0 rows
sum(!is.na(lookup$name_candy_nutrition))
lookup %>% count(candy_id) %>% filter(n > 1)


############################################################

#scaling process

#begin scaling the data because it is normalized by batch
bf_by_batch <- candy_trends_long %>%
  filter(candy == "Butterfinger") %>%
  group_by(batch) %>%
  summarise(bf_mean = mean(search_interest))

# get each batch's factor. For example, batch 0's Butterfinger divided by that batch's Butterfinger
bf_by_batch <- bf_by_batch %>%
  mutate(factor = bf_mean[batch == 0] / bf_mean)

# multiply every candy in a batch by that batch's factor
candy_trends_scaled <- candy_trends_long %>%
  left_join(bf_by_batch %>% select(batch, factor), by = "batch") %>%
  mutate(scaled_interest = search_interest * factor)

#check 
candy_trends_scaled %>%
  filter(candy == "Butterfinger") %>%
  group_by(batch) %>%
  summarise(mean(scaled_interest))

#over year
trends_summary <- candy_trends_scaled %>%
  group_by(candy) %>%
  summarise(avg_search_interest = mean(scaled_interest))



master <- lookup %>%
  left_join(candy_power_wide, by = c("name_candy_power" = "competitorname")) %>%
  left_join(trends_summary, by = c("name_candy_trend" = "candy")) %>%
  left_join(candy_nutrition %>% select(-candy_name, -usda_description), by = "fdc_id") %>%
  mutate(
    in_trends    = !is.na(name_candy_trend),
    in_nutrition = !is.na(fdc_id)
  )



# drop the matching columns and put the key columns first
master <- master %>%
  select(-name_candy_trend, -name_candy_nutrition, -fdc_id) %>%
  relocate(candy_id, name_candy_power, in_trends, in_nutrition)

# save both one master for analysis and the other as lookup as the record of how candies were matched
write_csv(master, "data/candy_master.csv")
write_csv(lookup, "data/candy_lookup.csv")


