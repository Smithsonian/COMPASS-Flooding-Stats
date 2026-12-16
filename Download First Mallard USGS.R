# Download first Mallard Branch Data

library(tidyverse)
library(dataRetrieval)
library(lubridate)

# Station and parameter information
site_id <- "USGS-381142122015801"
parameter_cd <- "00065"

# Get station metadata
site_info <- read_waterdata_monitoring_location(
  monitoring_location_id = site_id
)

# Get water level time series metadata
ts_info <- read_waterdata_ts_meta(
  monitoring_location_id = site_id,
  parameter_code = parameter_cd
)

# Inspect available time series
ts_info %>%
  sf::st_drop_geometry() %>%
  select(any_of(c(
    "time_series_id",
    "parameter_name",
    "statistic_id",
    "unit_of_measure",
    "begin",
    "end"
  )))

# Get station metadata
site_info <- read_waterdata_monitoring_location(
  monitoring_location_id = site_id
)

# Get water level time series metadata
ts_info <- read_waterdata_ts_meta(
  monitoring_location_id = site_id,
  parameter_code = parameter_cd
)

# Inspect available time series
ts_info %>%
  sf::st_drop_geometry() %>%
  select(any_of(c(
    "time_series_id",
    "parameter_name",
    "statistic_id",
    "unit_of_measure",
    "begin",
    "end"
  )))

# Determine period of record
start_date <- min(as.Date(ts_info$begin), na.rm = TRUE)
end_date <- max(as.Date(ts_info$end), na.rm = TRUE)

# Generate annual query intervals
date_ranges <- tibble(
  year = seq(year(start_date), year(end_date))
) %>%
  mutate(
    start = pmax(
      as.Date(paste0(year, "-01-01")),
      start_date
    ),
    end = pmin(
      as.Date(paste0(year, "-12-31")),
      end_date
    )
  )

# Download data year by year
water_level_raw <- map2(
  date_ranges$start,
  date_ranges$end,
  function(start, end) {
    
    message("Downloading: ", start, " to ", end)
    
    read_waterdata_continuous(
      monitoring_location_id = site_id,
      parameter_code = parameter_cd,
      time = c(
        paste0(start, "T00:00:00Z"),
        paste0(end, "T23:59:59Z")
      )
    )
  }
) %>%
  bind_rows()

# Format data
water_level <- water_level_raw %>%
  mutate(
    datetime = with_tz(time, "UTC"),
    water_level_ft = as.numeric(value),
    water_level_m = water_level_ft * 0.3048
  ) %>%
  distinct(time_series_id, datetime, .keep_all = TRUE) %>%
  arrange(datetime)

# Save data
# write_csv(
#   water_level,
#   paste0(site_id, "_water_level.csv")
# )
# 
# saveRDS(
#   water_level,
#   paste0(site_id, "_water_level.rds")
# )

ggplot(water_level,
       aes(x = datetime, y = water_level_m,
           group = time_series_id)) +
  geom_line(linewidth = 0.3) +
  labs(
    x = NULL,
    y = "Gage height (m)",
    title = site_id
  ) +
  theme_bw()


# Gauge 
# 
# Good Morning — I wanted to follow up regarding the datum offset at our gage at First Mallard Branch.  
# Our team has completed one rapid static survey and are planning on conducting a second survey to ensure consistency.  
# At this time the offset is considered preliminary, but we have no expectations that the results will change following the second survey which we plan on completing this fall.

# Difference between NAVD88 and local site datum:  22.19 feet
# Note that the local datum appears to have changed several times over the course of the station operation.  
# This offset is only applicable for the most recent period starting 3/10/26.  
# We may be able to extend that period earlier to include WY25; 
# however we need to confirm that no changes were made to the configuration of the gear.
# Once the offset is finalized, the results will be available through Water Data for the Nation.
# Let me know if you have any more questions.  I am excited to hear more about your work.


file <- "data/water_level/SFNERR/643/SFBFMWQ.csv"

lines <- read_lines(file)

# Identify the actual column headers
start <- which(
  str_detect(lines, "Station_Code") &
    str_detect(lines, "DateTimeStamp")
)[1]

# Identify the beginning of the footer
end <- which(
  str_detect(lines, "\\*+Legend\\*+")
)[1] - 1

# Read only the relevant lines
df <- read_csv(
  I(paste(lines[start:end], collapse = "\n")),
  show_col_types = FALSE,
  guess_max = 100000
) %>% 
  mutate(DateTimeStamp = lubridate::mdy_hm(DateTimeStamp))

ggplot(df, aes(x = DateTimeStamp, y = Depth)) +
  geom_line() + 
  ggtitle("NERR Record (MLW)")

