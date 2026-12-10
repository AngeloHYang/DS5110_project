library(tidyverse); library(janitor); library(lubridate)

# STEP 1: Find the yearly CSV files for 2019-2024 in the project folder (including subfolders)
files <- list.files(pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
files <- files[str_detect(basename(files), "2019|2020|2021|2022|2023|2024")]
files   # check that exactly 6 files are listed, one per year

# STEP 2: Check that every file has the same column names before combining
# (reads only the first 5 rows of each file, so it's fast)
map(files, ~ names(clean_names(read_csv(.x, n_max = 5, col_types = cols(.default = "c")))))

# STEP 3: Read each file as text and stack them into one dataframe
# Reading everything as text ("c") prevents type clashes between years
gse_raw <- map_dfr(files, ~ read_csv(.x, col_types = cols(.default = "c")) |> clean_names())
nrow(gse_raw)                    # total rows across all six years
head(gse_raw$service_date, 10)   # shows what the dates look like

# Rows per year, read straight from the text (should show 2019 through 2024)
count(gse_raw, year = str_extract(service_date, "\\d{4}"))

# STEP 4: Convert service_date from text to a real date
# ymd() reads year-month-day dates (2019-01-01); mdy() reads month/day/year dates (1/1/2019)
# coalesce() keeps whichever of the two worked for each row
# Dates that neither function recognizes become NA (missing)
gse <- gse_raw |>
  mutate(service_date = coalesce(
    ymd(str_extract(service_date, "^\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}"), quiet = TRUE),
    mdy(str_extract(service_date, "^\\d{1,2}/\\d{1,2}/\\d{4}"), quiet = TRUE)))

# STEP 5: is.na() marks the dates that failed to convert; sum() counts them
# The script stops here if any failed, so no rows get silently deleted
n_failed <- sum(is.na(gse$service_date))
n_failed
if (n_failed > 0) {
  print(head(gse_raw$service_date[is.na(gse$service_date)], 10))  # examples of failed dates
  stop("Some dates failed to convert - see the examples printed above")
}

# STEP 6: Keep only 2019-2024 (a safety check in case any file has extra dates)
gse <- gse |> filter(year(service_date) >= 2019, year(service_date) <= 2024)

range(gse$service_date)                  # should be 2019-01-01 to 2024-12-31
count(gse, year = year(service_date))    # rows per year

# STEP 7: Save the combined data so the CSVs don't need to be reloaded each time
write_rds(gse, "gse_2019_2024.rds")

# Preview the first 1,000 rows (viewing millions of rows can freeze RStudio)
View(head(gse, 1000))