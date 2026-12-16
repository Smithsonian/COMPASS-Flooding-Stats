# Find cutoffs 

naip_analysis <- read_csv("input_tables/NAIP_threshold_exploration.csv")

ggplot(naip_analysis, aes(x = value, color = cover)) +
  geom_rug() +
  geom_density() +
  facet_wrap(.~site)
  

class_rank <- naip_analysis %>%
  filter(!is.na(value)) %>%
  group_by(cover, site) %>%
  summarise(
    median_ndvi = median(value),
    min_ndvi = min(value),
    max_ndvi = max(value),
    .groups = "drop"
  ) %>%
  arrange(site, desc(median_ndvi)) %>%
  group_by(site) %>%
  mutate(
    rank = row_number(),
    next_cover = lead(cover),
    next_max = lead(max_ndvi),
    threshold = (min_ndvi + next_max) / 2,
    gap = min_ndvi - next_max,
    overlap = gap < 0,
    min_threshold = min(threshold, na.rm = T)
  ) %>%
  ungroup() %>% 
  filter(threshold == min_threshold)

write_csv(class_rank, "output/ndvi_thresholds.csv")
