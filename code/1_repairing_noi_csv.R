## Load libraries and functions

library(tidyverse)
library(janitor)

source("fxns.R")

## Repairing NOI csv

### Resolve the newlines issue

noi_txt_raw <- read_lines("data/raw/noi_21_26_broken.csv")

# take first row of colnames and save to make it the header
noi_txt_header <- tibble(raw_txt = noi_txt_raw) |> 
  slice(1)

# repairing newline problem where newlines in a field create a newline in the csv

noi_txt_tibble <- tibble(raw_txt = noi_txt_raw) |> 
  # remove header row
  slice(-1) |> 
  mutate(
    # if the string begins with a quote " then integer, we know it's the start of a row. Flag that as true.
    valid_start = str_detect(raw_txt, "^\"[0-9]+"),
    # create a group id depending on if the row had a valid start. If so, give it a row number. If not make it NA.
    group_id = if_else(valid_start, row_number(),NA_integer_)
  ) |> 
  # For all the NA entries (rows that didn't have a valid start), give them the group number seen above.
  fill(group_id, .direction = "down") |> 
  # Group by group number.
  group_by(group_id) %>%
  # Create a new column called final_text that is the combined version of all of the rows with the same group_id
  summarize(
    final_text = str_flatten(raw_txt, collapse = " "),
    .groups = "drop"
  )

### Resolve the double quotes issue.

# parsing each string so it doesn't have unnecessary "

# it's okay when there's a " at the beginning, the end, or part of ",". Flag when there's a quote where that's not the case

noi_txt_bad_rows <- noi_txt_tibble |> 
  mutate(quote = str_detect(final_text, "(?<!^|,)\"(?!$|,)")
  )

# applying regex to txt

noi_txt_tibble_no_quote <- noi_txt_tibble |> 
  mutate(raw_txt = str_remove_all(final_text,"(?<!^|,)\"(?!$|,)")) |> 
  select(raw_txt)

noi_txt <- bind_rows(
  noi_txt_header,
  noi_txt_tibble_no_quote  
)

### Read and write the repaired txt file into a csv.

noi_raw <- read_csv(paste(noi_txt$raw_txt, collapse = "\n"),col_names = TRUE) |> 
  clean_names()

write_csv(noi_raw,"data/raw/noi_21_26_fixed.csv")
