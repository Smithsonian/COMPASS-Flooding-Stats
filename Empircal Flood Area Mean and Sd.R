# Mean areas
library(tidyverse)

empirical_areas <- read_csv("empirical_flood_heights_vs_areas.csv")

empirical_areas_summary <- empirical_areas %>% 
  group_by(site_id) %>% 
  summarise(area_sd = sd(area_m2),
            area_m2 = mean(area_m2)
            ) %>% 
  filter(site_id %in% c("SweetHall", "GCREW", "GoodwinIsland")) %>% 
  select(site_id, area_m2, area_sd) %>% 
  arrange(area_m2)

write_csv(empirical_areas_summary, "empirical_areas_mean_sd.csv")

