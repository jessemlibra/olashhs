library(readr)
library(dplyr)
library(purrr)

combine_csv_folder <- function(folder_path,
                               pattern = "\\.csv$",
                               recursive = FALSE,
                               write_output = FALSE,
                               output_name = "combined_output.csv") {
  
  # list csv files
  csv_files <- list.files(
    path = folder_path,
    pattern = pattern,
    full.names = TRUE,
    recursive = recursive
  )
  
  if (length(csv_files) == 0) {
    stop("No CSV files found in folder.")
  }
  
  message("Combining ", length(csv_files), " CSV files...")
  
  # read and bind
  combined_df <- csv_files %>%
    map_dfr(~ read_csv(.x, show_col_types = FALSE) %>% mutate(source_file = basename(.x)))
  
  # optionally write file out
  if (write_output) {
    out_path <- file.path(folder_path, output_name)
    write_csv(combined_df, out_path)
    message("Written combined file to: ", out_path)
  }
  
  return(combined_df)
}