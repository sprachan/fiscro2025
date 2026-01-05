# DESCRIPTION ------------------------------------------------------------------
#> This script fits linear regression models to investigate how eBird use has
#> changed over time and how Fish Crow and (control) American Robin abundance
#> have changed over time.

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation
library(lubridate) # easy to work with dates
library(here) # reproducible file paths

# plotting
library(ggplot2) 
library(viridis) # color-blind friendly color scales
library(lemon) # some customizations in axes

# create arrow pointer to data set
ds <- open_dataset(here('data', 'parquet'))

# plot path
plot_path <- here('outputs', 'figures')

source(here('scripts', '00functions.R'))

# Load Data --------------------------------------------------------------------
df <-  mutate(ds, year = year(observation_date)) |>
       dplyr::filter(year > 2011,
              year <= 2024,
              state_code == 'US-ME')|>
             dplyr::collect() 

abundance_yearly <- df |>
  summarize(.by = c(year, species_code),
            num_lists = n(),
            num_birds = sum(observation_count, na.rm = TRUE),
            obs_freq = sum(species_observed)/num_lists,
            num_presences = sum(species_observed)) |>
  tidyr::pivot_wider(names_from = species_code,
                     values_from = c(obs_freq, num_birds, num_lists,
                                     num_presences)) |>
  dplyr::select(-num_lists_amecro,
                -num_lists_fiscro) |>
  rename(num_lists = num_lists_amerob) |>
  arrange(year) |>
  mutate(year_reg = year - 2012) # rescale years to go from 0 -> 12


abundance_daily <- df |>
  summarize(.by = c(observation_date, species_code),
            num_lists = n(),
            num_birds = sum(observation_count, na.rm = TRUE),
            obs_freq = sum(species_observed)/num_lists,
            num_presences = sum(species_observed)) |>
  tidyr::pivot_wider(names_from = species_code,
                     values_from = c(obs_freq, num_birds, num_lists,
                                     num_presences)) |>
  dplyr::select(-num_lists_amecro,
                -num_lists_fiscro) |>
  rename(num_lists = num_lists_amerob) |>
  arrange(observation_date) |>
  mutate(year = lubridate::year(observation_date),
         year_reg = year - 2012) # rescale years to go from 0 -> 12

# Plot all data ----------------------------------------------------------------
## Prep data for plotting
plot_df_yearly <- tidyr::pivot_longer(abundance_yearly, 
                                cols = c(obs_freq_fiscro,
                                         obs_freq_amerob,
                                         obs_freq_amecro,
                                         num_lists),
                                names_to = 'metric',
                                values_to = 'y') |>
             mutate(metric_clean = case_when(metric == 'num_lists' ~ "(d) eBird Checklists",
                                             metric == 'obs_freq_amerob' ~ '(c) American Robin',
                                             metric == 'obs_freq_fiscro' ~ '(a) Fish Crow',
                                             metric == 'obs_freq_amecro' ~ '(b) American Crow'),
                    metric_clean = factor(metric_clean, 
                                          levels = c('(a) Fish Crow',
                                                     '(b) American Crow',
                                                     '(c) American Robin',
                                                     '(d) eBird Checklists'),
                                          ordered = TRUE)) 

plot_df_daily <- tidyr::pivot_longer(abundance_daily, 
                                      cols = c(obs_freq_fiscro,
                                               obs_freq_amerob,
                                               obs_freq_amecro,
                                               num_lists),
                                      names_to = 'metric',
                                      values_to = 'y') |>
  mutate(metric_clean = case_when(metric == 'num_lists' ~ "(d) eBird Checklists",
                                  metric == 'obs_freq_amerob' ~ '(c) American Robin',
                                  metric == 'obs_freq_fiscro' ~ '(a) Fish Crow',
                                  metric == 'obs_freq_amecro' ~ '(b) American Crow'),
         metric_clean = factor(metric_clean, 
                               levels = c('(a) Fish Crow',
                                          '(b) American Crow',
                                          '(c) American Robin',
                                          '(d) eBird Checklists'),
                               ordered = TRUE)) 

## Plot
all_plot_yearly <-  ggplot(data = plot_df_yearly, aes(x = year, y = y))+
             geom_point()+
  facet_wrap(facets = vars(metric_clean),
             scales = 'free_y')+
             theme_bw()+
             theme(strip.background = element_rect(fill = NA,
                                                   color = 'white'),
                   strip.text = element_text(hjust = 0))+
             scale_x_continuous(breaks = seq(2012, 2024, by = 2))+
             labs(x = 'Year',
                  y = 'Observation Frequency \n # Checklists')

all_plot_daily <-  ggplot(data = plot_df_daily, aes(x = observation_date, y = y))+
  geom_point(alpha = 0.5)+
  facet_wrap(facets = vars(metric_clean),
             scales = 'free_y')+
  theme_bw()+
  theme(strip.background = element_rect(fill = NA,
                                        color = 'white'),
        strip.text = element_text(hjust = 0))+
  labs(x = 'Date',
       y = 'Observation Frequency \n # Checklists')


# Plots for Figure --------------------------------------------------------------
bird_daily <- dplyr::filter(plot_df_daily, metric != 'num_lists')
bird_yearly <- dplyr::filter(plot_df_yearly, metric != 'num_lists')

bird_plot <- ggplot()+
  geom_point(data = bird_daily,
             aes(x = observation_date,
                 y = log10(y+0.01)),
             alpha = 0.1)+
  geom_line(data = bird_yearly,
             aes(x = lubridate::ymd(paste0(year, '-01-01')),
                 y = log10(y+0.01)),
             col = 'red',
            lty = 'dashed')+
  geom_point(data = bird_yearly,
            aes(x = lubridate::ymd(paste0(year, '-01-01')),
                y = log10(y+0.01)),
            col = 'red')+
  facet_wrap(facets = vars(metric_clean),
             scales = 'free_y',
             nrow = 3)+
  theme_bw()+
  theme(strip.background = element_rect(fill = NA,
                                        color = 'white'),
        strip.text = element_text(hjust = 0))+
  labs(x = 'Year',
       y = 'log10(Observation Frequency)')

ggsave(here(plot_path, 'occurrence_change.png'),
       plot = bird_plot,
       height = 7,
       width = 8,
       units = 'in',
       dpi = 600)