# DESCRIPTION ------------------------------------------------------------------
#> This script fits a penalized cubic regression spline to seasonal observation
#> data. These models show that Fish Crows now have established seasonal 
#> patterns.

# Dependencies -----------------------------------------------------------------
# working with data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation
library(lubridate) # easy to work with dates
library(here) # reproducible file paths

# plotting
library(ggplot2) 
library(viridis) # color-blind friendly color scales

# modeling
library(mgcv) # GAMs

source(here('scripts', '00functions.R'))
plot_path <- here('outputs', 'figures')

# Set up data ------------------------------------------------------------------
seasonal_patterns <- open_dataset(here('data', 'parquet'))|>
  mutate(year = year(observation_date),
         week = week(observation_date),
         state = substr(state_code, 4, 6)) |>
  filter(week < 53,# get rid of extra leap year data))
         year >= 2012,
         year < 2025) |>
  group_by(year, state, week, species_code) |>
  summarize(num_lists = n(),
            obs = sum(species_observed)/num_lists) |>
  ungroup() |>
  collect() |>
  arrange(year, week)

obs_freq <- dplyr::select(seasonal_patterns, -num_lists) |>
  mutate(state_species = paste(state, species_code, sep = '_'),
         year = as.numeric(year))

model_df <- dplyr::select(seasonal_patterns, -num_lists) |>
  tidyr::pivot_wider(names_from = c('state', 'species_code'),
                     values_from = obs)

num_lists <- dplyr::select(seasonal_patterns, -obs, -species_code) |>
  dplyr::distinct() |> # remove duplicates from having multiple ME species
  dplyr::mutate(week_start = week_to_date(week)) |>
  dplyr::mutate(state_lab = ifelse(state == 'ME', '(a) Maine', '(b) New York'))
num_lists_summ <- dplyr::summarize(num_lists, .by = c(state_lab, week),
                                   avg_lists = mean(num_lists),
                                   se_lists = sd(num_lists)/sqrt(n()))
grand_summ <- dplyr::summarize(num_lists, .by = state_lab,
                               avg_lists = mean(num_lists),
                               sd_lists = sd(num_lists),
                               min_lists = min(num_lists),
                               max_lists = max(num_lists))
# Visualize eBird usage --------------------------------------------------------
ebd_plot <- ggplot(num_lists, aes(x = week, y = num_lists))+
  geom_ribbon(data = num_lists_summ,
              aes(y = avg_lists,
                  ymin = avg_lists-se_lists,
                  ymax = avg_lists+se_lists),
              alpha = 0.25)+
  geom_point(aes(color = year))+
  stat_summary(fun = 'mean', geom = 'line', lwd = 0.5)+
  scale_color_viridis()+
  scale_x_continuous(breaks = seq(1, 52, by = 4),
                     labels = week_to_date)+
  theme_custom()+
  theme(strip.text = element_text(hjust = 0, size = 12),
        axis.text = element_text(size = 10),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title = element_text(size = 12),
        legend.text = element_text(size = 10))+
  facet_wrap(facets = vars(state_lab), scales = 'free_y', nrow = 2)+
  labs(x = 'Week of', y = 'Number of Checklists', col = 'Year')

ggsave(here(plot_path, 'list_variation_plot.tif'),
       plot = ebd_plot,
       height = 8,
       width = 10,
       units = 'in',
       dpi = 600)
# Basic visualization ----------------------------------------------------------
of_plot <- ggplot(seasonal_patterns,
                  aes(x = week, y = obs, color = year))+
  geom_point()+
  facet_wrap(facets = vars(state, species_code),
             scales = 'free_y')+
  scale_color_viridis()+
  theme_bw()
print(of_plot)

# Fit splines for each year ----------------------------------------------------
# Prep data
split_df <- split(model_df, f = model_df$year)

## Fish Crow --------------------------------------------------
ME_fiscro_ys <- lapply(split_df,
                       FUN = \(x) gam(ME_fiscro ~ s(week,
                                                    bs = 'cc',
                                                    k = 10),
                                      data = x))
ME_fiscro_ys_fits <- lapply(ME_fiscro_ys,
                            FUN = fitted.values) |>
  tibble::enframe(name = 'year',
                  value = 'fitted') |>
  tidyr::unnest(cols = c(fitted)) |>
  mutate(state_species = 'ME_fiscro',
         week = model_df$week)

NY_fiscro_ys <- lapply(split_df,
                       FUN = \(x) gam(NY_fiscro ~ s(week,
                                                    bs = 'cc',
                                                    k = 10),
                                      data = x))
NY_fiscro_ys_fits <- lapply(NY_fiscro_ys,
                            FUN = fitted.values) |>
  tibble::enframe(name = 'year',
                  value = 'fitted') |>
  tidyr::unnest(cols = c(fitted)) |>
  dplyr::mutate(state_species = 'NY_fiscro',
                week = model_df$week)

## American Robin -------------------------------------------------
ME_amerob_ys_fits <- lapply(split_df,
                            FUN = \(x) gam(ME_amerob ~ s(week,
                                                         bs = 'cc',
                                                         k = 10),
                                           data = x)) |>
  lapply(FUN = fitted.values) |>
  tibble::enframe(name = 'year',
                  value = 'fitted') |>
  tidyr::unnest(cols = c(fitted)) |>
  dplyr::mutate(state_species = 'ME_amerob',
                week = model_df$week)

## American Crow -----
ME_amecro_ys_fits <- lapply(split_df,
                            FUN = \(x) gam(ME_amecro ~ s(week,
                                                         bs = 'cc',
                                                         k = 10),
                                           data = x)) |>
  lapply(FUN = fitted.values) |>
  tibble::enframe(name = 'year',
                  value = 'fitted') |>
  tidyr::unnest(cols = c(fitted)) |>
  dplyr::mutate(state_species = 'ME_amecro',
                week = model_df$week)


# Plotting ---------------------------------------------------------------------
plot_df <- bind_rows(ME_amerob_ys_fits, ME_fiscro_ys_fits, ME_amecro_ys_fits,
                     NY_fiscro_ys_fits) |>
  mutate(year = as.numeric(year)) |>
  full_join(obs_freq, by = join_by(year, week, state_species)) |>
  mutate(clean_label = case_when(state_species == 'ME_amerob' ~ '(d) American Robins in Maine',
                                 state_species == 'ME_fiscro' ~ '(a) Fish Crows in Maine',
                                 state_species == 'NY_fiscro' ~ '(b) Fish Crows in New York',
                                 state_species == 'ME_amecro' ~ '(c) American Crows in Maine'),
         clean_label = factor(clean_label,
                              levels = c('(a) Fish Crows in Maine',
                                         '(b) Fish Crows in New York',
                                         '(c) American Crows in Maine',
                                         '(d) American Robins in Maine'),
                              ordered = TRUE),
         week_start = week_to_date(week))

seasonal_plot <- ggplot(data = plot_df, aes(x = week))+
  geom_point(aes(y = obs, col = factor(year)), alpha = 0.2)+
  geom_line(aes(y = fitted,
                group = year,
                col = factor(year)),
            lwd = 1)+
  facet_wrap(facets = vars(clean_label),
             scales = 'free_y',
             nrow = 3,
             axes = 'all')+
  theme_bw()+
  scale_color_viridis_d(end = 0.99)+
  labs(y = 'Observation Frequency',
       x = 'Week of',
       color = 'Year')+
  scale_x_continuous(breaks = seq(1, 52, by = 4),
                     labels = week_to_date)+
  theme(strip.background = element_rect(fill = NA,color = 'white'),
        strip.text = element_text(hjust = 0, size = 12),
        axis.text = element_text(size = 10),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title = element_text(size = 12),
        strip.placement = 'outside')

seasonal_plot+theme(axis.title = element_text(size = 12),
                    axis.text = element_text(size = 10),
                    strip.text = element_text(size = 12),
                    strip.placement = 'outside')

ggsave(here(plot_path, 'phenology_plot.tif'),
       plot = seasonal_plot,
       height = 8,
       width = 10,
       units = 'in',
       dpi = 600)
