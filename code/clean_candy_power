# ~ DATA WRANGLING CANDY DATASET ~

#Load Data Sets
library(tidyverse)
library(googlesheets4)
library(knitr)
library(kableExtra)

#Read Data Set
candy <- read_sheet("https://docs.google.com/spreadsheets/d/1UU1QpnaQ4bYm4nJICE_ZuT4Fw65ZZRkjPecC9oET-Zw/edit?gid=0#gid=0")

#Cleaning Data Set
candy_clean <- candy %>%
  pivot_longer(cols = chocolate:pluribus, names_to = "type",values_to = "has_type")

candy_clean <- candy_clean %>%
  filter(has_type == 1)

candy_clean <- candy_clean %>%
  select(-has_type)

#Changing format of percentages
candy_clean <- candy_clean %>%
  mutate(sugarpercent = round(sugarpercent * 100, 1),
         pricepercent = round(pricepercent * 100, 1),
         winpercent   = round(winpercent, 1))

#Selecting attributes
candy_clean <- candy_clean %>%
  select(competitorname, type, sugarpercent, pricepercent, winpercent)

#View tidied data
View(candy_clean)
