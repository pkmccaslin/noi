## Import libraries and functions

library(tidyverse)
source("fxns.R")

### Identifying leads

# Value the following:
#   
# - Recent entry (past two years gets 1 point, past year gets 2 point, past 6 months gets 3 points)
# - Mentions one of water, wind, fire, storm, hurricane (1 point)
# - Mentions one of pipe, pool, flood, plumbing, window, floor, kitchen, hallway, room (1 point)
# - "Total loss" (2 points)
  
noi_raw <- read_csv("data/raw/noi_21_26_fixed.csv")
noi_narrow <- read_csv("data/clean/noi_narrow.csv")

# define interest level
noi_interest_level <- noi_narrow |> 
  mutate(
    recent = case_when(
      # 9/2025 and greater
      year == 2025 & month >= 9 ~ 3,
      # 3/2025 and greater
      year == 2025 & month >= 3 ~ 2,
      # 3/2024 and greater
      year == 2024 & month >= 3 ~ 1,
      .default = 0
    ),
    damage_type = case_when(
      str_detect(alleged_acts_or_omissions_of_the_insurer, "\\b(water|wind|fire|storm|hurricane)\\b") ~ 1,
      TRUE ~ 0
    ),
    detail = case_when(
      str_detect(alleged_acts_or_omissions_of_the_insurer, "\\b(pipe|pool|flood|plumbing|window|floor|kitchen|hallway|room|dog|roof|injury|injuries|mold)\\b") ~ 1,
      TRUE ~ 0
    ),
    total_loss = case_when(
      str_detect(alleged_acts_or_omissions_of_the_insurer, "total loss") ~ 2,
      TRUE ~ 0
    ),
    interest_level = recent + damage_type + detail + total_loss
  ) |> 
  # only take entries longer than 100 characters
  filter(alleged_acts_length >= 100) |> 
  # only need interest level and sr_no to join on
  select(sr_no, interest_level) |> 
  # arrange highest to lowest
  arrange(desc(interest_level)) |> 
  # take the highest 500 entries
  slice(1:500)

# taking from raw NOI to avoid text preprocessing
noi_leads <- noi_raw |> 
  # join interest level by sr_no
  left_join(noi_interest_level, by = "sr_no") |> 
  # only take entries that received an interest level
  filter(!is.na(interest_level)) |> 
  # only capitalize first letter of insurer name
  mutate(insurer_name = str_to_title(insurer_name),
         # coalesce denied and disputed columns
         denied_disputed = case_when(
           !is.na(damage_estimate_amount) & str_detect(damage_estimate_amount,"\\$") ~ as.integer(parse_number(damage_estimate_amount)),
           !is.na(disputed_amount) & str_detect(disputed_amount, "\\$") ~ as.integer(parse_number(disputed_amount)),
           .default = NA_integer_
         )) |> 
  # arrange highest to lowest
  arrange(desc(interest_level)) |> 
  select(interest_level, alleged_acts_or_omissions_of_the_insurer, denied_disputed, notice_number, submission_date, insurer_name, claimant_name, claimant_email, claimant_city, attorney_name, attorney_email, attorney_firm_name)

write.csv(noi_leads, "data/clean/noi_leads.csv")
