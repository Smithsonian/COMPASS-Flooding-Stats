

# Query Erie

noaa_id <- 9063085

params <- VulnToolkit::noaa.parameters(noaa_id) %>% 
  mutate(startDate = format(lubridate::ymd_hm(startDate), format = "%Y%m%d"),
         endDate = format(lubridate::ymd_hm(endDate), format = "%Y%m%d")
  )

(params)

msl <- VulnToolkit::noaa(begindate = min(params$startDate),
                         enddate = max(params$endDate),
                         station = noaa_id,
                         interval = "monthly",
                         datum = "IGLD",
                         units = "meters",
                         met=F
)

# annualize
msl_annual <- msl %>%
  dplyr::group_by(Year) %>%
  dplyr::summarise(MSL = mean(MSL),
                   MHW = mean(MHW)) %>%
  dplyr::mutate(MSL = MSL * 100,
                MHW = MHW * 100
  ) %>% 
  dplyr::filter(complete.cases(MSL))


plot(msl_annual$Year, msl_annual$MSL)

lm1 <- lm(MSL~Year, data = msl_annual)
summary(lm1)


# 2. Interpolate missing data
msl_spline <- loess(MSL ~ Year, data = msl_annual)

msl_annual$msl_smoothed <- predict(msl_spline, newdata = msl_annual$Year)
lines(msl_annual$Year, msl_annual$msl_smoothed)

msl_hourly <- VulnToolkit::noaa(begindate = "20240101",
                         enddate = "20241231",
                         station = noaa_id,
                         interval = "hourly",
                         datum = "IGLD",
                         units = "meters",
                         met=F,
                         continuous = TRUE)

names(msl_hourly) <- c("time_GMT", "wl", "station") 

msl_hourly <- msl_hourly %>% 
  mutate(year = year(time_GMT),
         month = month(time_GMT),
         day = day(time_GMT))

ggplot(msl_hourly, aes(x = time_GMT, y = wl)) +
  geom_line() +
  facet_wrap(.~month, scale = "free_x") +
  geom_hline(yintercept = mean(msl_hourly$wl, na.rm = T), col = "red")

msl_hourly_floods <- msl_hourly %>% 
  mutate(above_or_below_mwl = wl > mean(msl_hourly$wl, na.rm = T),
         row_n = 1:n(),
         flood_ebb_count = NA) %>% 
  filter(complete.cases(wl))

msl_hourly_floods$flood_ebb_count[1] <- 1

for (i in 2:nrow(msl_hourly_floods)) {
  
  msl_hourly_floods$flood_ebb_count[i] <- ifelse(msl_hourly_floods$above_or_below_mwl[i] == msl_hourly_floods$above_or_below_mwl[i-1],
                            msl_hourly_floods$flood_ebb_count[i-1], msl_hourly_floods$flood_ebb_count[i-1]+1)
  
}

msl_floods_classified <- msl_hourly_floods %>% 
  group_by(station, year, above_or_below_mwl, flood_ebb_count) %>% 
  summarise(mean_wl = mean(wl,na.rm=T),
            max_wl = max(wl, na.rm=T),
            min_wl = min(wl, na.rm=T),
            time_start = min(time_GMT, na.rm=T),
            time_end = max(time_GMT + hours(1), na.rm=T)
            ) %>% 
  ungroup() %>% 
  filter(above_or_below_mwl == T) %>% 
  mutate(time_hours = as.numeric(difftime(time_end, time_start, units = "hour")),
         max_flood_height =  max_wl-mean(msl_hourly$wl, na.rm = T),
         mean_flood_height = mean_wl - mean(msl_hourly$wl, na.rm = T)
         )  %>% 
  filter(time_hours != 0)

ggplot(msl_floods_classified, aes(x = max_flood_height, y = time_hours)) +
  geom_point() +
  scale_x_log10() +
  scale_y_log10()

ggplot(msl_floods_classified, aes(x = time_hours)) +
  geom_density() +
  scale_x_log10()

median_threshold <- quantile(msl_floods_classified$max_flood_height,0.5)
high_threshold <- quantile(msl_floods_classified$max_flood_height,0.936)
max_flood <- max(msl_floods_classified$max_flood_height)

msl_floods_classified <- msl_floods_classified %>% 
  mutate(flood_class = case_when(max_flood_height<=median_threshold ~ "low",
                                 max_flood_height>median_threshold&max_flood_height<=high_threshold ~ "medium",
                                 # max_flood_height == max_flood ~ "annual max",
                                 .default = "high"
                                 ))

ggplot(msl_floods_classified, aes(x = max_flood_height, y = time_hours)) +
  geom_point(aes(color = flood_class)) +
  scale_x_log10() +
  scale_y_log10()

msl_floods_summarise <- msl_floods_classified %>% 
  group_by(flood_class) %>% 
  summarise(time_hours = mean(time_hours),
            max_flood_height = mean(max_flood_height),
            mean_flood_height = mean(mean_flood_height),
            n = n()
            )

ggplot(msl_floods_classified, aes(y = mean_flood_height,
                                  x = max_flood_height
                                  )) +
  geom_point(aes(color = flood_class)) +
  geom_abline(slope = 0.5)


