library(tidyverse); library(lubridate)

# Load the combined 2019-2024 data saved by gse_combine_years.R
gse <- read_rds("gse_2019_2024.rds")
nrow(gse)   # starting number of rows

# ------------------------------------------------------------------
# STEP 1: Convert gated_entries to numbers and remove bad rows
# ------------------------------------------------------------------
gse <- gse |> mutate(gated_entries = as.numeric(gated_entries))

sum(is.na(gse$gated_entries))              # rows with missing counts
sum(gse$gated_entries < 0, na.rm = TRUE)   # rows with negative counts (impossible)
sum(is.na(gse$stop_id))                    # rows with no station
summary(gse$gated_entries)                 # check the max: does it look possible?

gse <- gse |> filter(!is.na(gated_entries), gated_entries >= 0, !is.na(stop_id))

# ------------------------------------------------------------------
# STEP 2: Remove duplicates
# ------------------------------------------------------------------
n_before <- nrow(gse)
gse <- distinct(gse)
n_before - nrow(gse)   # exact duplicate rows removed

# Rows that repeat the same date, time, station and line but have different counts
key_dups <- gse |> count(service_date, time_period, stop_id, route_or_line) |> filter(n > 1)
nrow(key_dups)         # if this is large, look at head(key_dups) and ask before continuing
gse <- gse |> distinct(service_date, time_period, stop_id, route_or_line, .keep_all = TRUE)

# ------------------------------------------------------------------
# STEP 3: Aggregate to one total per station per day
# Adds up the 30-minute periods AND the lines (transfer stations like
# Park Street appear once per line)
# ------------------------------------------------------------------
# Make stop_id match the GTFS style used later (place_wondl -> place-wondl)
gse <- gse |> mutate(stop_id = str_replace_all(stop_id, "_", "-"))

daily <- gse |>
  group_by(stop_id, service_date) |>
  summarise(entries = sum(gated_entries),
            station_name = first(station_name), .groups = "drop")
nrow(daily)

# ------------------------------------------------------------------
# STEP 4: Keep normal weekdays only (drop weekends, holidays, Christmas week)
# Holidays are calculated from their rules, so no dates are typed by hand
# ------------------------------------------------------------------
# nth weekday of a month (wday: Monday = 1 ... Sunday = 7)
nth_wday <- function(year, month, wday, n) {
  first <- make_date(year, month, 1)
  first + days((wday - wday(first, week_start = 1)) %% 7) + weeks(n - 1)
}
# Fixed-date holidays on a weekend are observed on Friday or Monday
observed <- function(d) {
  case_when(wday(d, week_start = 1) == 6 ~ d - days(1),
            wday(d, week_start = 1) == 7 ~ d + days(1),
            TRUE ~ d)
}

years <- 2019:2024
holidays <- c(
  observed(make_date(years, 1, 1)),         # New Year's Day
  nth_wday(years, 1, 1, 3),                 # MLK Day (3rd Monday of January)
  nth_wday(years, 2, 1, 3),                 # Presidents' Day (3rd Monday of February)
  nth_wday(years, 4, 1, 3),                 # Patriots' Day (3rd Monday of April)
  nth_wday(years, 6, 1, 1) - weeks(1),      # Memorial Day (last Monday of May)
  observed(make_date(2021:2024, 6, 19)),    # Juneteenth (holiday from 2021)
  observed(make_date(years, 7, 4)),         # Independence Day
  nth_wday(years, 9, 1, 1),                 # Labor Day (1st Monday of September)
  nth_wday(years, 10, 1, 2),                # Indigenous Peoples' Day (2nd Monday of October)
  observed(make_date(years, 11, 11)),       # Veterans Day
  nth_wday(years, 11, 4, 4),                # Thanksgiving (4th Thursday of November)
  nth_wday(years, 11, 4, 4) + days(1),      # Day after Thanksgiving
  observed(make_date(years, 12, 25)))       # Christmas
sort(holidays)   # spot-check: Patriots' Day 2024 should be 2024-04-15

daily <- daily |>
  filter(wday(service_date, week_start = 1) <= 5,                  # Monday-Friday
         !service_date %in% holidays,
         !(month(service_date) == 12 & day(service_date) >= 24))   # Christmas week
nrow(daily)

# ------------------------------------------------------------------
# STEP 5: Remove disruption days (shutdowns, storms, data glitches)
# A day counts as disrupted if it's below 50% of that station's median
# for the same month. Using the month (not the year) keeps COVID-era
# drops from being flagged as disruptions.
# ------------------------------------------------------------------
daily <- daily |>
  mutate(year = year(service_date), month = month(service_date)) |>
  group_by(stop_id, year, month) |>
  mutate(typical = median(entries)) |>
  ungroup()

sum(daily$entries < 0.5 * daily$typical)   # number of disruption days removed
daily_clean <- daily |> filter(entries >= 0.5 * typical) |> select(-typical)

# ------------------------------------------------------------------
# STEP 6: Keep comparable stations
# A station must have at least 150 valid weekdays in BOTH 2019 and 2024
# (this drops stations that didn't exist in 2019, like the Green Line Extension)
# ------------------------------------------------------------------
coverage <- daily_clean |> count(stop_id, year, name = "n_days")
keep_ids <- coverage |>
  filter(year %in% c(2019, 2024), n_days >= 150) |>
  count(stop_id) |>
  filter(n == 2) |>
  pull(stop_id)
length(keep_ids)   # number of stations kept

daily_clean <- daily_clean |> filter(stop_id %in% keep_ids)

# ------------------------------------------------------------------
# STEP 7: Summarize
# Median is used instead of mean so event days (Red Sox games, etc.)
# don't distort the numbers
# ------------------------------------------------------------------
station_names <- daily_clean |>
  group_by(stop_id) |>
  summarise(station_name = first(station_name))

# Monthly summary (for time series plots)
station_month <- daily_clean |>
  mutate(month_date = floor_date(service_date, "month")) |>
  group_by(stop_id, month_date) |>
  summarise(median_weekday = median(entries), n_days = n(), .groups = "drop")

# Yearly summary (for the panel model)
station_year <- daily_clean |>
  group_by(stop_id, year) |>
  summarise(median_weekday = median(entries), n_days = n(), .groups = "drop")

# One row per station: 2019 vs 2024 and the recovery ratio (main analysis)
recovery <- station_year |>
  filter(year %in% c(2019, 2024)) |>
  select(stop_id, year, median_weekday) |>
  pivot_wider(names_from = year, values_from = median_weekday, names_prefix = "entries_") |>
  mutate(recovery_ratio = entries_2024 / entries_2019) |>
  left_join(station_names, by = "stop_id")

summary(recovery$recovery_ratio)   # most stations should be below 1 (not fully recovered)

# ------------------------------------------------------------------
# STEP 8: Add station locations and filter to Boston
# Download the MBTA GTFS zip (https://cdn.mbta.com/MBTA_GTFS.zip), unzip it
# into your project folder, and change the path below to where stops.txt is
# ------------------------------------------------------------------
stops <- read_csv("MBTA_GTFS/stops.txt", col_types = cols(.default = "c")) |>
  filter(location_type == "1") |>                       # 1 = parent station
  select(stop_id, stop_lat, stop_lon, municipality) |>
  mutate(stop_lat = as.numeric(stop_lat), stop_lon = as.numeric(stop_lon))

recovery <- recovery |> left_join(stops, by = "stop_id")
recovery |> filter(is.na(stop_lat))   # stations that didn't match: check these by name

recovery_boston <- recovery |> filter(municipality == "Boston")
nrow(recovery_boston)                 # number of Boston stations in the final table

# ------------------------------------------------------------------
# STEP 9: Save the cleaned outputs
# ------------------------------------------------------------------
write_rds(daily_clean,     "ridership_daily_clean.rds")
write_rds(station_month,   "ridership_station_month.rds")
write_rds(station_year,    "ridership_station_year.rds")
write_rds(recovery_boston, "ridership_recovery_boston.rds")
view(daily_clean)
view(station_month)
view(station_year)
view(recovery_boston)