# GCREW elevation change
library(readxl)
set <- read_xlsx("data/elevation/source_studies/GCREW_elevation_change/2025-10-15_clean_set_elevation.xlsx") %>% 
  filter(Pipe == "no",
         Flag_code == 0) %>% 
  mutate(`Elevation(cm)` = as.numeric(`Elevation(cm)`),
         ) %>% 
  arrange(Plot, Pin, Years) %>% 
  group_by(Plot, Pin) %>% 
  mutate( Elevation_T1 = mean(`Elevation(cm)`[Timepoint == "T1"], na.rm = TRUE),
          Elevation_change = `Elevation(cm)` - Elevation_T1)


ggplot(set, aes(x = Years, y = Elevation_change)) +
  geom_point(aes(color = Treatment, shape = Chamber)) +
  facet_wrap(.~Plot, scale = "free") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
  geom_smooth(aes(group = paste(Treatment, Chamber), color = Chamber),
              method = "lm")

ggplot(set, aes(x = Years, y = Elevation_change)) +
  geom_point(aes(color = Treatment, shape = Pipe)) +
  # facet_wrap(Chamber~Plot, scale = "free") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
  geom_smooth(method = "lm")


library(tidyverse)
library(brms)
library(tidybayes)
library(posterior)

dat <- set %>%
  mutate(
    time = Years - min(Years),
    Treatment = ifelse(Chamber == "out", "Amb", Treatment),
    Treatment = factor(
      Treatment,
      levels = c("Amb", "Elev",
                 "Elev +N", "Amb +N")
    ),
    CO2 = as.integer(Treatment %in% c("Elev", "Elev +N")),
    N = as.integer(Treatment %in% c("Amb +N", "Elev +N")),
    Plot = factor(Plot),
    Chamber = factor(
      Chamber,
      levels = c("out", "in")
    ),
    pin_id = interaction(Plot, Chamber, Pin, drop=TRUE)
  ) %>% 
  rename(Elevation = `Elevation(cm)`)


priors <- c(
  # Population-level slopes
  prior(normal(0, 0.5), class = "b"),
  prior(normal(0.3, 0.5), class = "b", coef = "time"),
  
  # Plot-level slope variation
  prior(normal(0, 0.3), class = "sd",
        group = "Plot", coef = "time"),
  
  # Pin-level slope variation
  prior(normal(0, 0.5), class = "sd",
        group = "pin_id", coef = "time"),
  
  # Residual error
  prior(normal(0, 2), class = "sigma")
)

fit <- brm(
  Elevation_change ~ 0 +
    time +
    time:CO2 +
    time:N +
    time:CO2:N +
    time:Chamber +
    (0 + time | Plot) +
    (0 + time | pin_id),
  data = dat,
  prior = priors,
  family = gaussian(),
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  control = list(adapt_delta = 0.9),
  refresh = 100
)

dir.create("Stan_output", showWarnings = FALSE)

saveRDS(fit, "Stan_output/elevation_change_model.rds")
fit <- readRDS("Stan_output/elevation_change_model.rds")

library(posterior)

draws <- as_draws_df(fit) %>%
  as_tibble() %>%
  select(
    .chain, .iteration, .draw,
    starts_with("b_"),
    starts_with("sd_"),
    starts_with("cor_"),
    sigma
  ) %>%
  pivot_longer(
    cols = -c(.chain, .iteration, .draw),
    names_to = "parameter",
    values_to = "value"
  )

ggplot(draws, aes(x = .iteration, y = value)) +
  geom_line(aes(color = as.character(.chain))) +
  facet_wrap(.~parameter, scale = "free_y")

ggplot(draws, aes(x = value)) +
  geom_density(aes(color = as.character(.chain))) +
  facet_wrap(.~parameter, scale = "free")

parameter_summary <- draws %>%
  group_by(parameter) %>%
  summarise(
    mean = mean(value),
    median = median(value),
    sd = sd(value),
    q025 = quantile(value, 0.025),
    q975 = quantile(value, 0.975),
    p_positive = mean(value > 0),
    p_negative = mean(value < 0),
    .groups = "drop"
  ) %>%
  mutate(
    significant = q025 > 0 | q975 < 0
  )

parameter_summary
