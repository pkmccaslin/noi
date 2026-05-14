library(tidyverse) # contains dplyr, purrr, lubridate, stringr, readr, ggplot2
library(janitor)
library(sf)

lower_df <- function(input_df){
  names <- colnames(input_df)
  output_df <- input_df
  names <- colnames(output_df)
  for (name in names){
    if (is.character(output_df[[name]])){
      output_df[[name]] <- tolower(output_df[[name]])
      #print('yes')
    } else {
      output_df[[name]] <- output_df[[name]]
      #print('no')
    }
  }
  return(output_df)
}

clean_df <- function(input_df){
  temp <- input_df %>%
    clean_names() %>%
    lower_df()
  return(temp)
  
}

clean_string <- function(x) {
  x %>%
    str_trim() %>%                        # remove leading/trailing whitesp
    str_to_lower() %>%                    # lowercase
    str_replace_all("&", "and") %>%       # replace & with "and"
    str_replace_all("[^a-z0-9]+", "_") %>% # replace non-alphanumeric with underscore
    str_replace_all("_{2,}", "_") %>%      # collapse multiple underscores
    str_remove("^_+|_+$")                 # remove leading/trailing underscores
}

Negate("%in%") -> `%notin%`

# function to convert quarter to datetime format

quarter_to_datetime <- function(quarter) {
  year <- str_extract(quarter, "\\d{4}")
  quarter <- str_extract(quarter, "\\d(?=$)")
  # quarters start on months 1, 4, 7, 10
  month <- as.integer(quarter) * 3 - 2
  quarter_date <- ymd(paste(year, month, "01", sep = "-"))
  
  return(quarter_date)
  
}

check_cols_across_years <- function(df_list) {
  
  col_names_by_year <- df_list |>
    map(names)
  
  # columns that appear in every year
  all_cols <- col_names_by_year |> reduce(union)
  # any column that doesn't appear in every year
  common_cols <- col_names_by_year |> reduce(intersect)
  
  # see which column appears in collective columns but not each year
  return(
    paste0("These columns appear in some columns, but not all: ", setdiff(all_cols, common_cols))
    )
}
