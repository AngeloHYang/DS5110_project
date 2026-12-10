library(tidyverse); library(lubridate); library(scales)
library(patchwork)   # combines charts; install once with install.packages("patchwork")

# ==================================================================
# SETUP: load the cleaned ridership files
# ==================================================================
daily   <- read_rds("ridership_daily_clean.rds")      # one row per station per valid weekday
monthly <- read_rds("ridership_station_month.rds")    # median weekday entries per station per month
yearly  <- read_rds("ridership_station_year.rds")     # median weekday entries per station per year
boston  <- read_rds("ridership_recovery_boston.rds")  # Boston stations + recovery ratio

# Keep Boston stations only (the project's study area)
boston_ids <- boston$stop_id
daily   <- daily   |> filter(stop_id %in% boston_ids)
monthly <- monthly |> filter(stop_id %in% boston_ids)
yearly  <- yearly  |> filter(stop_id %in% boston_ids)

# Station names, and an order from least to most recovered (used on chart axes)
names_lookup  <- boston |> select(stop_id, station_name)
station_order <- boston |> arrange(recovery_ratio) |> pull(station_name) |> unique()

# Quarterly table: median weekday entries per station per quarter
quarterly <- daily |>
  mutate(quarter_date = floor_date(service_date, "quarter")) |>
  group_by(stop_id, quarter_date) |>
  summarise(median_weekday = median(entries), n_days = n(), .groups = "drop") |>
  mutate(year = year(quarter_date), quarter = paste0("Q", quarter(quarter_date)))

# Add station names, plus year and month-name columns for the monthly charts
yearly    <- yearly    |> left_join(names_lookup, by = "stop_id")
quarterly <- quarterly |> left_join(names_lookup, by = "stop_id")
monthly   <- monthly   |> left_join(names_lookup, by = "stop_id") |>
  mutate(year = factor(year(month_date)), month = month(month_date, label = TRUE))

# Each station's 2019 level, used to show later periods as "% of 2019"
base_2019 <- yearly |> filter(year == 2019) |> select(stop_id, base = median_weekday)

# Folders for the saved charts
dir.create("plots", showWarnings = FALSE)
dir.create("plots/stations", showWarnings = FALSE)

# Shared color scale for the "% of 2019" heatmaps: red = below 2019, green = above
fill_vs_2019 <- scale_fill_gradient2(low = "firebrick", mid = "white", high = "darkgreen",
                                     midpoint = 1, labels = percent)

# ==================================================================
# YEARLY COMPARISON
# ==================================================================

# Chart 1: all Boston stations combined, one bar per year
system_year <- yearly |> group_by(year) |> summarise(total = sum(median_weekday))

p1 <- ggplot(system_year, aes(x = factor(year), y = total)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = comma(round(total))), vjust = -0.4, size = 3.5) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.08))) +
  labs(title = "Typical weekday entries at Boston stations, 2019-2024",
       subtitle = "Sum of each station's median weekday gated entries",
       x = NULL, y = "Entries per weekday") +
  theme_minimal(base_size = 12)
p1
ggsave("plots/01_yearly_total.png", p1, width = 8, height = 5, dpi = 300)

# Chart 2: each station's 2024 ridership as a share of 2019 (ranked)
p2 <- boston |>
  mutate(station_name = factor(station_name, levels = station_order)) |>
  ggplot(aes(x = recovery_ratio, y = station_name, fill = recovery_ratio >= 1)) +
  geom_col(show.legend = FALSE) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  scale_x_continuous(labels = percent) +
  scale_fill_manual(values = c(`TRUE` = "darkgreen", `FALSE` = "firebrick")) +
  labs(title = "2024 ridership as a share of 2019, by station",
       subtitle = "Dashed line = fully recovered (100%)",
       x = "2024 median weekday entries as % of 2019", y = NULL) +
  theme_minimal(base_size = 11)
p2
ggsave("plots/02_recovery_by_station.png", p2, width = 8, height = 10, dpi = 300)

# Chart 3: heatmap of every station in every year, as % of its 2019 level
yearly_index <- yearly |>
  left_join(base_2019, by = "stop_id") |>
  mutate(index = median_weekday / base,
         station_name = factor(station_name, levels = station_order))

p3 <- ggplot(yearly_index, aes(x = factor(year), y = station_name, fill = index)) +
  geom_tile(color = "white") +
  geom_text(aes(label = percent(index, accuracy = 1)), size = 2.6) +
  fill_vs_2019 +
  labs(title = "Ridership each year compared with 2019, by station",
       subtitle = "100% = same as the station's 2019 level",
       x = NULL, y = NULL, fill = "% of 2019") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())
p3
ggsave("plots/03_yearly_heatmap.png", p3, width = 8, height = 11, dpi = 300)

# ==================================================================
# QUARTERLY COMPARISON
# ==================================================================

# Chart 4: all Boston stations combined, quarter by quarter
system_quarter <- quarterly |>
  group_by(quarter_date) |>
  summarise(total = sum(median_weekday))

p4 <- ggplot(system_quarter, aes(x = quarter_date, y = total)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue") +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Typical weekday entries by quarter, 2019-2024",
       subtitle = "Sum of station medians, Boston stations",
       x = NULL, y = "Entries per weekday") +
  theme_minimal(base_size = 12)
p4
ggsave("plots/04_quarterly_trend.png", p4, width = 9, height = 5, dpi = 300)

# Chart 5: the same quarter compared across years (Q1 2019 vs Q1 2020 ...)
system_q <- quarterly |>
  group_by(year, quarter) |>
  summarise(total = sum(median_weekday), .groups = "drop")

p5 <- ggplot(system_q, aes(x = quarter, y = total, fill = factor(year))) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = comma) +
  scale_fill_viridis_d() +
  labs(title = "Each quarter compared across years",
       subtitle = "Sum of station medians, Boston stations",
       x = NULL, y = "Entries per weekday", fill = "Year") +
  theme_minimal(base_size = 12)
p5
ggsave("plots/05_quarter_by_year.png", p5, width = 9, height = 5, dpi = 300)

# Chart 6: heatmap of every station in every quarter, as % of its 2019 level
quarterly_index <- quarterly |>
  left_join(base_2019, by = "stop_id") |>
  mutate(index = median_weekday / base,
         station_name = factor(station_name, levels = station_order))

p6 <- ggplot(quarterly_index, aes(x = quarter_date, y = station_name, fill = index)) +
  geom_tile(width = 92) +
  fill_vs_2019 +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  labs(title = "Quarterly ridership compared with 2019, by station",
       subtitle = "100% = same as the station's 2019 level",
       x = NULL, y = NULL, fill = "% of 2019") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())
p6
ggsave("plots/06_quarterly_heatmap.png", p6, width = 10, height = 11, dpi = 300)

# ==================================================================
# MONTHLY COMPARISON
# ==================================================================

# Chart 7: all Boston stations combined, one line per year across the months
system_month <- monthly |>
  group_by(month_date, year, month) |>
  summarise(total = sum(median_weekday), .groups = "drop")

p7 <- ggplot(system_month, aes(x = month, y = total, color = year, group = year)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_y_continuous(labels = comma) +
  scale_color_viridis_d() +
  labs(title = "Monthly typical weekday entries, each year compared",
       subtitle = "Sum of station medians, Boston stations",
       x = NULL, y = "Entries per weekday", color = "Year") +
  theme_minimal(base_size = 12)
p7
ggsave("plots/07_monthly_by_year.png", p7, width = 9, height = 5, dpi = 300)

# Chart 8: heatmap of every station in every month, as % of its 2019 level
monthly_index <- monthly |>
  left_join(base_2019, by = "stop_id") |>
  mutate(index = median_weekday / base,
         station_name = factor(station_name, levels = station_order))

p8 <- ggplot(monthly_index, aes(x = month_date, y = station_name, fill = index)) +
  geom_tile(width = 31) +
  fill_vs_2019 +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  labs(title = "Monthly ridership compared with 2019, by station",
       subtitle = "100% = same as the station's 2019 level",
       x = NULL, y = NULL, fill = "% of 2019") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())
p8
ggsave("plots/08_monthly_heatmap.png", p8, width = 12, height = 11, dpi = 300)

# ==================================================================
# ONE PAGE PER STATION: yearly, quarterly and monthly together
# ==================================================================
plot_station <- function(id) {
  station <- names_lookup$station_name[names_lookup$stop_id == id][1]
  y <- yearly    |> filter(stop_id == id)
  q <- quarterly |> filter(stop_id == id)
  m <- monthly   |> filter(stop_id == id)
  
  p_year <- ggplot(y, aes(x = factor(year), y = median_weekday)) +
    geom_col(fill = "steelblue") +
    scale_y_continuous(labels = comma) +
    labs(title = "By year", x = NULL, y = "Median weekday entries") +
    theme_minimal(base_size = 10)
  
  p_quarter <- ggplot(q, aes(x = quarter_date, y = median_weekday)) +
    geom_line(color = "steelblue") +
    geom_point(color = "steelblue", size = 1) +
    scale_y_continuous(labels = comma) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    labs(title = "By quarter", x = NULL, y = NULL) +
    theme_minimal(base_size = 10)
  
  p_month <- ggplot(m, aes(x = month, y = median_weekday, color = year, group = year)) +
    geom_line() +
    geom_point(size = 1) +
    scale_y_continuous(labels = comma) +
    scale_color_viridis_d() +
    labs(title = "By month, each year", x = NULL, y = "Median weekday entries", color = "Year") +
    theme_minimal(base_size = 10)
  
  (p_year | p_quarter) / p_month +
    plot_annotation(title = station,
                    subtitle = "Median weekday gated entries, 2019-2024")
}

# Preview one station in RStudio first
plot_station(boston_ids[1])

# Save one PNG per station in plots/stations/
for (id in boston_ids) {
  station <- names_lookup$station_name[names_lookup$stop_id == id][1]
  file_name <- paste0("plots/stations/",
                      str_replace_all(station, "[^A-Za-z0-9]+", "_"), ".png")
  ggsave(file_name, plot_station(id), width = 10, height = 7, dpi = 200)
}