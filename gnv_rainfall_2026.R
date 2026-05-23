# 1. Load libraries
library(readnoaa)
library(tidyverse)
library(lubridate)
library(zoo)   # For rolling sums
library(purrr) # For mapping functions over multiple windows
library(kableExtra)
library(stringr)    # For str_detect

# 2. Define IDs
id_airport    <- "USW00012816" # Gainesville Regional Airport (Modern)
id_university <- "USC00083321" # Gainesville 2 NE (1953-Present)
id_legacy     <- "USC00083316" # Gainesville 3 WSW (1890-Present)

# 3. Download Data separately
cat("Downloading historical data...\n")

# Create data directory if missing
if(!dir.exists("data")) dir.create("data")

download_new_data <- TRUE
# --- Station 1: Airport ---
air_data_file <- "data/gnv_precip_airport.RDS"
if(download_new_data | !file.exists(air_data_file)){
  df_air <- readnoaa::noaa_daily(station = id_airport, 
                                 start_date = "1890-01-01",
                                 end_date = as.character(Sys.Date()),
                                 datatypes = "PRCP") %>% 
    mutate(source = "1_Airport")
  saveRDS(df_air, file = air_data_file)
} else { df_air <- readRDS(air_data_file) }
df_air$date %>% lubridate::year() %>% unique() %>% sort()
(end_date <- max(df_air$date[!is.na(df_air$prcp)]))

# --- Station 2: University ---
uni_data_file <- "data/gnv_precip_university.RDS"
if(download_new_data | !file.exists(uni_data_file)){
  df_uni <- readnoaa::noaa_daily(station = id_university, 
                                 start_date = "1890-01-01",
                                 end_date = as.character(Sys.Date()),
                                 datatypes = "PRCP") %>% 
    mutate(source = "2_University")
  saveRDS(df_uni, file = uni_data_file)
} else { df_uni <- readRDS(uni_data_file) }
df_uni$date %>% lubridate::year() %>% unique() %>% sort()

# --- Station 3: Legacy (The pre-1953 filler) ---
legacy_data_file <- "data/gnv_precip_legacy.RDS"
if(download_new_data | !file.exists(legacy_data_file)){
  df_legacy <- readnoaa::noaa_daily(station = id_legacy,
                                    start_date = "1890-01-01",
                                    end_date = as.character(Sys.Date()),
                                    datatypes = "PRCP") %>% 
    mutate(source = "3_Legacy")
  saveRDS(df_legacy, file = legacy_data_file)
} else { df_legacy <- readRDS(legacy_data_file) }
df_legacy$date %>% lubridate::year() %>% unique() %>% sort()


# 4. Combine and Process
rain_processed <- bind_rows(df_air, df_uni, df_legacy) %>%
  mutate(date = as.Date(date)) %>%
  filter(date <= end_date) %>% 
  # Priority Logic: Sort by date, then source (1 before 2 before 3)
  # distinct() keeps the highest priority station for any given day
  arrange(date, source) %>%
  distinct(date, .keep_all = TRUE) %>%
  # Pad the calendar starting from Jan 1 of the earliest year found
  complete(date = seq.Date(floor_date(min(date), "year"), 
                           end_date, by="day")) %>%
  mutate(
    year_val = year(date),
    precip_mm = prcp # Using lowercase 'prcp' as requested
  ) %>%
  group_by(year_val) %>%
  mutate(
    days_in_yr   = ifelse(leap_year(year_val[1]), 366, 365),
    days_missing = cumsum(as.numeric(is.na(precip_mm))),
    prop_missing = days_missing / cumsum(as.numeric(!is.na(date))),
    prop_missing_year = sum(is.na(precip_mm)) / days_in_yr,
    high_quality = prop_missing_year <= 0.05,
    cum_rain     = cumsum(coalesce(precip_mm, 0)),
    rain_in      = cum_rain / 25.4,
    plot_date    = as.Date(paste(2024, month(date), day(date), sep = "-"))
  ) %>%
  ungroup()

# 5. Generate the Yearly Summary
yearly_summary <- rain_processed %>%
  group_by(year_val) %>%
  summarise(
    total_rain_mm = sum(precip_mm, na.rm = TRUE),
    proportion_missing = first(prop_missing_year),
    days_recorded = sum(!is.na(precip_mm)),
    quality_flag = ifelse(proportion_missing <= 0.05, "High", "Low"),
    .groups = "drop"
  ) %>%
  arrange(desc(total_rain_mm))

head(yearly_summary, 10)
tail(yearly_summary, 10)

# Verification Check
cat("\n--- 1953 Data Check ---\n")
print(filter(yearly_summary, year_val == 1953))

yearly_summary %>% pull(proportion_missing) %>% table()
yearly_summary %>% arrange(year_val)
# 6. Plotting
current_year <- year(Sys.Date())

(cr <- ggplot(
  data = rain_processed %>% dplyr::filter(prop_missing_year <= .1), 
  mapping = aes(x = plot_date, 
                # y = cum_rain, 
                y = rain_in, 
                group = year_val)
  ) +
  # Low Quality: Faint grey
  geom_line(data = filter(rain_processed, year_val != current_year & !high_quality & prop_missing_year <= 0.1), 
            color = "black", alpha = 0.2) +
  # High Quality: Standard grey
  geom_line(data = filter(rain_processed, year_val != current_year & high_quality & prop_missing_year <= 0.1), 
            color = "black", alpha = 0.2) +
  # Current Year: Bold red
  geom_line(data = filter(rain_processed, year_val == current_year), 
            color = "red", linewidth = 1.4) +
    # # 1916: dark grey
    # geom_line(data = filter(rain_processed, year_val == 1916), 
    #           color = "grey20", alpha = 0.8) +
    scale_x_date(date_labels = "%b",
               date_breaks = "1 month") +
    coord_cartesian(xlim = as.Date(c("2024-01-01", "2024-05-30")), 
                    #ylim = c(0,600), 
                    ylim = c(0,25),
                    expand = F) + 
  theme_bw() +
  labs(
    title = paste0(length(unique(yearly_summary %>% filter(proportion_missing <= 0.1) %>% pull(year_val))), " Years of Gainesville Cumulative Rainfall"),
    x = "Month",
    # y = "Cumulative Rainfall (mm)",
    y = "Cumulative Rainfall (in)",
    caption = "Source: NOAA GHCN via readnoaa"
  ) + 
    theme(panel.grid.minor = element_blank()))
ggsave("rainfall.png", width = 5, height = 4, units = "in", dpi = 300)

# # which years are starting low in april??
# rain_processed %>% 
#   filter(plot_date >= "2024-05-01",
#          plot_date <= "2024-05-01",
#          #prop_missing < 0.1,
#          # prop_missing_year < 0.1, 
#          rain_in < 4) %>% 
#   arrange(rain_in) %>% 
#   select(year_val, prop_missing, prop_missing_year,  high_quality, cum_rain, rain_in)


# dryest years as of ...
plot_end_date <- lubridate::make_date(year = 2024,
                                      month = lubridate::month(end_date),
                                      day = lubridate::day(end_date))
rain_processed %>% 
  filter(plot_date == plot_end_date,
         prop_missing < 0.1) %>% 
  arrange(cum_rain) %>% 
  select(year_val, prop_missing, high_quality, cum_rain)


rain_processed %>% 
  filter(date > (Sys.Date()-14)) %>% 
  select(date, prcp, source, year_val, days_missing, prop_missing, cum_rain)

# =======================================================
# 7. Calculate Monthly Totals & Rolling Dry Periods
# =======================================================

cat("\nCalculating monthly and rolling totals...\n")

# A. Aggregate daily data to monthly data
monthly_rain <- rain_processed %>%
  # only include data up to the most recent complete month
  filter(date < floor_date(Sys.Date(), "month")) %>%
  # create a column to identify the month of each measurement
  mutate(month_yr = floor_date(date, "month")) %>%
  group_by(month_yr) %>%
  summarise(
    days_in_month = n(),
    missing_days = sum(is.na(precip_mm)),
    # Quality Control: If >3 missing days in a month, set to NA to prevent false "dry" records
    monthly_precip_in = if_else(missing_days > 3, NA_real_, sum(precip_mm, na.rm = TRUE) / 25.4),
    .groups = "drop"
  ) %>%
  arrange(month_yr)

# B. Function to calculate rolling sums and extract the 4 driest periods
get_driest_periods <- function(window_size) {
  monthly_rain %>%
    mutate(
      # Calculate rolling sum (align = "right" puts the sum on the final month of the window)
      roll_sum_in = zoo::rollsum(monthly_precip_in, k = window_size, fill = NA, align = "right"),
      # Determine the starting month of the window for labeling
      start_month = lag(month_yr, window_size - 1),
      # Create a clean label for the time period (e.g., "Jan 1980 - Mar 1980")
      period = paste0(format(start_month, "%b %Y"), " - ", format(month_yr, "%b %Y"))
    ) %>%
    # Filter out incomplete windows (due to NAs or start of the time series)
    filter(!is.na(roll_sum_in)) %>%
    # Sort from driest to wettest
    arrange(roll_sum_in) %>%
    # Extract the lowest 4
    head(4) %>%
    # Format the data for the final wide table
    mutate(
      rank = paste0("Rank_", row_number()),
      label = sprintf("%s (%.2f in)", period, roll_sum_in),
      window = paste0(window_size, " Months")
    ) %>%
    select(window, rank, label) %>%
    pivot_wider(names_from = rank, values_from = label)
}

# C. Apply function across 3 to 9 month windows and combine into one table
rolling_windows <- 2:12
driest_rolling_table <- purrr::map_dfr(rolling_windows, get_driest_periods)

# D. Print the final table
cat("\n--- Top 4 Driest Rolling Periods (3-9 Months) ---\n")
# view(driest_rolling_table)
  
# =======================================================
# 8. Generate Conditional HTML Table
# =======================================================

cat("\nGenerating HTML table...\n")

# Apply conditional formatting and create the HTML table
html_table <- driest_rolling_table %>%
  # 1. Look across all columns that start with "Rank"
  mutate(across(starts_with("Rank"), ~ if_else(
    str_detect(., "2026"), 
    # 2. If the cell contains 2026, wrap it in inline CSS for red, bold text
    kableExtra::cell_spec(., format = "html", color = "red", bold = TRUE), 
    # 3. Otherwise, leave the cell's contents exactly as they are
    .
  ))) %>%
  # 4. Create the HTML table. 'escape = FALSE' is required to let our red text CSS render
  kableExtra::kbl(
    format = "html", 
    escape = FALSE, 
    col.names = c("Window", "1st Driest", "2nd Driest", "3rd Driest", "4th Driest"),
    caption = "Lowest Rolling Rainfall Periods (Gainesville)"
  ) %>%
  # 5. Apply a clean, striped Bootstrap theme
  kableExtra::kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"), 
    full_width = FALSE,
    position = "left"
  )

# Print the table to your RStudio Viewer pane
print(html_table)

# Save the table as an actual HTML file in your working directory
# kableExtra::save_kable(html_table, file = "driest_rolling_periods.html")
cat("Table saved to 'driest_rolling_periods.html'\n")


# =======================================================
# 9. Create Conditional Plot of All Rolling Totals
# =======================================================

cat("\nGenerating conditional plot of all rolling totals...\n")

# A. Create the base 'long-format' dataset for all rolling totals
all_rolling_data <- rolling_windows %>%
  # Use purrr::map_dfr to iterate and combine the results
  purrr::map_dfr(function(window_size) {
    monthly_rain %>%
      # Ensure data quality control is applied before calculating rollsum
      # A month with >3 missing days is NA, so a rolling total using it must be NA.
      mutate(
        roll_sum_in = zoo::rollsum(monthly_precip_in, k = window_size, fill = NA, align = "right"),
        
        # Identification variables
        window = window_size,
        # Create a variable for conditional color mapping: logic for red lines.
        is_2026_period = format(month_yr, "%Y") == "2026"
      ) %>%
      # Remove NA's to keep the data clean. These are at the start of the time series or due to QC issues.
      filter(!is.na(roll_sum_in))
  })

# B. Generate the plot
(rolling_plot <- ggplot(
  data = all_rolling_data, 
  mapping = aes(x = window, y = roll_sum_in)) +
    # 1. Base Layer: Default lines for all periods
    geom_segment(
      mapping = aes(
        x = window - 0.2,       # Span to the left (controls horizontal width)
        xend = window + 0.2,    # Span to the right
        y = roll_sum_in,        # Keep y starting and ending at the same level
        yend = roll_sum_in,
        color = is_2026_period
      ),
      linewidth = 1,            # Controls vertical thickness
      alpha = 0.2
    ) +
    
    # 2. Highlight Layer: Red lines for 2026 (Wider and thicker)
    geom_segment(
      data = all_rolling_data %>% filter(is_2026_period), 
      mapping = aes(
        x = window - 0.35,      # Make the 2026 lines extend further left...
        xend = window + 0.35,   # ...and further right
        y = roll_sum_in,
        yend = roll_sum_in
      ),
      color = "red",
      linewidth = 1.5,          # Make the red lines thicker
      alpha = 1                 # Fully opaque
    ) +
    # Map colors: FALSE (not 2026) -> black, TRUE (is 2026) -> red
    scale_color_manual(values = c("FALSE" = "black", "TRUE" = "red")) +
    # Ensure only the requested integer x-axis breaks.
    scale_x_continuous(breaks = rolling_windows) +
    # Standard styling
    theme_bw() +
    # Clear labels
    labs(
      title = paste("All Rolling Rainfall Totals (" , length(unique(year(monthly_rain$month_yr))), " Years)"),
      subtitle = "Red lines represent any time period ending in 2026",
      x = "Months Included in Total",
      y = "Total Rainfall (in)",
      caption = "Gainesville Regional Airport (USW00012816)\nGainesville 2 NE (USC00083321)\nGainesville 3 WSW (USC00083316)\nSource: NOAA GHCN via readnoaa"
    ) +
    # Remove unnecessary grid lines for cleaner comparison of windows.
    theme(panel.grid.minor = element_blank(),
          legend.position = "none") # Hide the redundant color legend
)

(rolling_plot2 <- ggplot(
  data = all_rolling_data, 
  mapping = aes(x = window, y = roll_sum_in, group = window)) +
    # 1. Base Layer: Default lines for all periods
    geom_violin() +
    
    # 2. Highlight Layer: Red lines for 2026 (Wider and thicker)
    geom_segment(
      data = all_rolling_data %>% filter(is_2026_period), 
      mapping = aes(
        x = window - 0.35,      # Make the 2026 lines extend further left...
        xend = window + 0.35,   # ...and further right
        y = roll_sum_in,
        yend = roll_sum_in
      ),
      color = "red",
      linewidth = 1.5,          # Make the red lines thicker
      alpha = 1                 # Fully opaque
    ) +
    # Map colors: FALSE (not 2026) -> black, TRUE (is 2026) -> red
    scale_color_manual(values = c("FALSE" = "black", "TRUE" = "red")) +
    # Ensure only the requested integer x-axis breaks.
    scale_x_continuous(breaks = rolling_windows) +
    # Standard styling
    theme_bw() +
    # Clear labels
    labs(
      title = paste("All Rolling Rainfall Totals (" , length(unique(year(monthly_rain$month_yr))), " Years)"),
      subtitle = "Red lines represent any time period ending in 2026",
      x = "Months Included in Total",
      y = "Total Rainfall (in)",
      caption = "Gainesville Regional Airport (USW00012816)\nGainesville 2 NE (USC00083321)\nGainesville 3 WSW (USC00083316)\nSource: NOAA GHCN via readnoaa"
    ) +
    # Remove unnecessary grid lines for cleaner comparison of windows.
    theme(panel.grid.minor = element_blank(),
          legend.position = "none") # Hide the redundant color legend
)

# C. Save the plot to a file
ggsave("all_rolling_rain.png", plot = rolling_plot, width = 6, height = 4.5, units = "in", dpi = 300)
cat("Plot saved to 'all_rolling_rain.png'\n")