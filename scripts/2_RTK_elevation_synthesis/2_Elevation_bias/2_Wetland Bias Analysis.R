# Point analysis
library(tidyverse)

error_points <- read_csv("output/NASA/tabs/elevation_errors_rtk.csv") %>% 
  filter(position == "wetland")

data_exploration <- ggplot(error_points, aes(x = elevation_navd88_geoid12b,
                               y = elevation_DEM)) +
  geom_point(aes(shape = position, text = study_id)) +
  facet_wrap(.~site_id, scale = "free") +
  geom_abline(slope = 1, intercept = 0)
(data_exploration)

error_summary <- error_points %>% 
  group_by(site_id) %>% 
  summarise(mean_error = mean(elevation_error, na.rm = T),
            error_lower = quantile(elevation_error, 0.25, na.rm = T),
            error_upper = quantile(elevation_error, 0.75, na.rm = T),
            n = n(),
            sd_error = sd(elevation_error,  na.rm = T)
            ) %>% 
  ungroup() %>% 
  mutate(se = sd_error / sqrt(n))
(error_summary)
View(error_summary)

View(error_points)

gcw_only <- error_points %>% 
  filter(site_id == "GCW")

ggplot(gcw_only, aes(x = elevation_navd88_geoid12b, color = study_id)) +
  geom_density() +
  geom_rug()

gcw_summary <- gcw_only %>% 
  group_by(study_id, year) %>% 
  summarise(mean_elv = mean(elevation_navd88_geoid12b, na.rm = T),
            n = n(),
            sd_error = sd(elevation_navd88_geoid12b,  na.rm = T)
  ) %>% 
  ungroup() %>% 
  mutate(se = sd_error / sqrt(n)) %>% 
  filter(n > 5)
(gcw_summary)
View(gcw_summary)
plot(gcw_summary$year, gcw_summary$mean_elv)
lm(gcw_summary$mean_elv~gcw_summary$year)

library(tidyverse)
library(leaflet)

pal <- colorFactor(
  palette = "Dark2",
  domain = gcw_only$study_id
)

leaflet(gcw_only) %>%
  addProviderTiles(providers$Esri.WorldImagery) %>%
  addCircleMarkers(
    lng = ~longitude,
    lat = ~latitude,
    radius = 5,
    color = ~pal(study_id),
    fillColor = ~pal(study_id),
    fillOpacity = 0.8,
    weight = 1,
    label = ~paste(study_id, round(elevation_navd88_geoid12b,2), sep = "-")
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = ~paste(study_id),
    title = "Study ID",
    opacity = 1
  )
  