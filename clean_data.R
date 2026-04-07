library(tidyverse)
library(Microsoft365R)
library(arrow)


# ------------------------------------------------------------
# 1. get data patch from onedrive
# ------------------------------------------------------------

odb <- get_business_onedrive()
data_path <- odb$list_items("Data/Crashes/csv")

# ------------------------------------------------------------
# 2. Locate the folder containing your crash CSVs
# ------------------------------------------------------------
# Replace with the actual path to your folder in OneDrive
FOLDER_PATH <- "Data/Crashes/csv"
crash_folder <- odb$get_item(FOLDER_PATH)


# ------------------------------------------------------------
# 3. Build the list of expected file names (2006–2025)
# ------------------------------------------------------------
years      <- 2006:2025
file_names <- paste0(years, "_Crashes.csv")


# ------------------------------------------------------------
# 4. Download & read each CSV into a list of data frames
# ------------------------------------------------------------
tmp_dir <- tempdir()

read_crash_file <- function(year, file_name) {
  local_path <- file.path(tmp_dir, file_name)
  
  # Try to download; return NULL with a warning if not found
  tryCatch({
    crash_folder$get_item(file_name)$download(dest = local_path, overwrite = TRUE)
    
    df <- read_csv(local_path, show_col_types = FALSE)
    df$year_source <- year   # tag each row with its source year
    message("  OK  : ", file_name, " (", nrow(df), " rows, ", ncol(df), " cols)")
    df
    
  }, error = function(e) {
    warning("SKIPPED: ", file_name, " — ", conditionMessage(e))
    NULL
  })
}

crash_list <- map2(years, file_names, read_crash_file)

# ------------------------------------------------------------
# 5. Combine all data frames, handling column mismatches
# ------------------------------------------------------------
# bind_rows fills missing columns with NA automatically,
# so files with slightly different field names combine safely.
crashes_all <- bind_rows(
  map(crash_list, ~ mutate(.x, across(everything(), as.character)))
) |>
  type.convert(as.is = TRUE)

write_parquet(crashes_all, "data/crashes_2006_2025.parquet")

rm(crash_list, col_coverage, crash_folder, od, crashes_all)
gc()

