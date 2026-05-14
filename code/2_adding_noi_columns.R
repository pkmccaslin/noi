## Import libraries and functions

library(tidyverse)
library(janitor)
library(lubridate)
source("fxns.R")

noi_raw <- read_csv("data/raw/noi_21_26_fixed.csv")

## Adding columns to NOI csv

### Adding datetime and type casting

# modifying master NOI

noi <- noi_raw |> 
  clean_df() |> 
  mutate(
    # adding datetime format
    datetime = mdy(str_remove(submission_date, "[:space:].*")),
    day = day(datetime),
    month = month(datetime),
    year = year(datetime)
  ) |> 
  mutate(
    # when the user classifies it as a denial, they enter the damage estimate amount and not the presuit settlement amount
    # this is prone to user error though
    noi_type = case_when(
      !is.na(damage_estimate_amount) & is.na(presuit_settlement_amount) ~ "denial",
      is.na(damage_estimate_amount) & !is.na(presuit_settlement_amount) ~ "not denial",
      TRUE ~ "unknown"
    ),
    unknown_damage_estimate = case_when(
      # if the amount is unknown, user enters unknown. Flagging this elsewhere so it's not NA
      damage_estimate_amount == "unknown" ~ TRUE,
      TRUE ~ FALSE
    ),
    unknown_disputed_amount = case_when(
      # if the amount is unknown, user enters unknown. Flagging this elsewhere so it's not NA
      disputed_amount == "unknown" ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  mutate(
    # convert all of these dollar amounts to integer type
    across(c(damage_estimate_amount,presuit_settlement_amount,damages_amount,attorney_fee,costs,disputed_amount), ~ as.integer(parse_number(.x))
    )
  )

### Commercial vs. residential

# all possible indicators of business, broken up by word boundaries
biz_pattern <- "\\b(inc|llc|association|assoc|ltd|co|corp|corporation|company|llp|assn)\\b"

condo_pattern <- "\\b(condo|condominium)\\b"

# at least 9,648 commercial
commercial_lookup <- noi |> 
  # filter down to strings that contain inc, llc, assoc, association, etc.
  filter(
    str_detect(claimant_name,biz_pattern)
  ) |> 
  # clean the claimant name by removing business words and any extra characters at the end
  mutate(clean_claimant_name = claimant_name |> 
           str_remove_all( biz_pattern) |> 
           str_remove_all("[^[:alnum:]]+$") |> 
           trimws()
  ) |> 
  # get the unique group of commercial claimant names
  distinct(clean_claimant_name) |> 
  select(clean_claimant_name) |> 
  mutate(is_commercial = TRUE)

condo_lookup <- noi |> 
  # filter down to strings that contain condo, condominium.
  filter(
    str_detect(claimant_name,condo_pattern)
  ) |> 
  # clean the claimant name by removing business words and any extra characters at the end
  mutate(clean_claimant_name = claimant_name |> 
           str_remove_all( biz_pattern) |> 
           str_remove_all(condo_pattern) |> 
           str_remove_all("[^[:alnum:]]+$") |> 
           trimws()
  ) |> 
  # get the unique group of commercial claimant names
  distinct(clean_claimant_name) |> 
  select(clean_claimant_name) |> 
  mutate(is_condo = TRUE)

noi <- noi |> 
  # create that same column of clean claimant names
  mutate(
    clean_claimant_name = claimant_name |> 
      str_remove_all( biz_pattern) |> 
      str_remove_all(condo_pattern) |> 
      str_remove_all("[^[:alnum:]]+$") |> 
      trimws()
  ) |> 
  # join that with the commercial df so now all commercial names with or without business words ahve commercial = TRUE
  left_join(commercial_lookup, by = "clean_claimant_name") |> 
  left_join(condo_lookup, by = "clean_claimant_name") |> 
  mutate(
    # use that commercial classification to label commercial or not
    prop_type = case_when(
      is.na(is_commercial) & is_condo ~ "condo",
      is_commercial & is_condo ~ "condo",
      is_commercial & is.na(is_condo) ~ "commercial",
      TRUE ~ "personal"
    )
  )

### Parsing allegation

# Adding info about alleged acts or omissions, including whether a hurricane is mentioned, what statute is mentioned, and the digit to letter ratio to identify nonsense. 

noi <- noi |> 
  mutate(
    alleged_acts_length = str_length(alleged_acts_or_omissions_of_the_insurer),
    # identify when a hurricane is mentioned with a regex that allows for common typos in "hurricane"
    # Matches: hurricane, huricane, hurican, huracane, and more
    hurricane = str_detect(alleged_acts_or_omissions_of_the_insurer, 
                           regex("hurr?ic[ae]ne?")),
    # search for statutes by regexing for the form ###.####
    legal = str_extract(alleged_acts_or_omissions_of_the_insurer,
                        regex("\\b\\d{3}\\.\\d{3,}\\b"))
  )

### Filtering down NOIs

# Filtered out notices that have been withdrawn

noi_active <- noi |> 
  filter(is_withdrawn == FALSE)

# dupe_fields <- c("sr_no","notice_number","submission_date","attorney_address","attorney_city","attorney_state","attorney_zip","claimant_address","claimant_city","claimant_state","claimant_zip","datetime","day")

# noi_broad <- noi |> 
#   distinct(-all_of(dupe_fields), .keep_all = TRUE)

# These dupes have the same claimant name and email, policy number, claim number, attorney name and email, and alleged acts or omissions.

noi_narrow <- noi |> 
  filter(is_withdrawn == FALSE) |> 
  distinct(claimant_name,claimant_email,policy_number,claim_number,attorney_name,attorney_email,alleged_acts_or_omissions_of_the_insurer, .keep_all = TRUE)

# find all of the unique combinations of core company id and insurer name. Should be 1-1. get_dupes identifies when the same core company id has different insurer names.

dupe_names <- noi |> 
  distinct(core_company_id,insurer_name) |> 
  get_dupes(core_company_id)

write_csv(noi, "data/clean/noi.csv")
write_csv(noi_narrow, "data/clean/noi_narrow.csv")
