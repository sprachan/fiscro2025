# DESCRIPTION ------------------------------------------------------------------
#> This script fits a penalized cubic regression spline to seasonal observation
#> data. These models show that Fish Crows now have established seasonal 
#> patterns.

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation
library(lubridate) # easy to work with dates

# plotting
library(ggplot2) # pretty, powerful plots
library(viridis) # color-blind friendly color scales
library(patchwork) # easily combining multiple ggplots

# modeling
library(mgcv) # GAMs

# Set up data ------------------------------------------------------------------
seasonal_patterns <- open_dataset(file.path('.', 'parquet_data')) |>
                     mutate(year = year(observation_date),
                            week = week(observation_date),
                            state = substr(state_code, 4, 6)) |>
                     filter(week < 53, # get rid of extra leap year data
                            species_code %in% c('fiscro', 
                                                'amerob')) |>
                     group_by(year, state, week, species_code) |>
                     summarize(num_lists = n(),
                               obs_freq = sum(species_observed)/num_lists) |>
                     ungroup() |>
                     collect() |>
                     arrange(year, week)

obs_freq <- select(seasonal_patterns, -num_lists) |>
            tidyr::pivot_wider(names_from = c('state',
                                              'species_code'),
                               values_from = 'obs_freq')
num_lists <- select(seasonal_patterns, -obs_freq) |>
             tidyr::pivot_wider(names_from = c('state',
                                               'species_code'),
                                values_from = 'num_lists')

# Basic vizualization ----------------------------------------------------------
of_plot <- ggplot(seasonal_patterns,
                  aes(x = week, 
                      y = obs_freq, 
                      color = year))+
           geom_point()+
           facet_wrap(facets = vars(state, species_code),
                      scales = 'free_y')+
           scale_color_viridis()+
           theme_bw()
print(of_plot)

# Fit splines for each year ----------------------------------------------------
# Prep data.
split_df <- split(obs_freq, f = obs_freq$year)

## Fish Crow --------------------------------------------------
ME_fiscro_ys <- lapply(split_df,
                       FUN = \(x) gam(ME_fiscro ~ s(week,
                                                     bs = 'cc',
                                                     k = 10),
                                      data = x))
ME_fiscro_ys_fits <- lapply(ME_fiscro_ys,
                            FUN = fitted.values) |>
                     tibble::enframe(name = 'year',
                                     value = 'ME_fitted') |>
                     tidyr::unnest(cols = c(ME_fitted))

NY_fiscro_ys <- lapply(split_df,
                       FUN = \(x) gam(NY_fiscro ~ s(week,
                                                    bs = 'cc',
                                                    k = 10),
                                      data = x))
NY_fiscro_ys_fits <- lapply(NY_fiscro_ys,
                            FUN = fitted.values) |>
                     tibble::enframe(name = 'year',
                                     value = 'NY_fitted') |>
                     tidyr::unnest(cols = c(NY_fitted))


# Combine NY and ME fiscro fits into one dataframe
fiscro_ys_fits <- data.frame(year = obs_freq$year,
                             week = obs_freq$week,
                             ME_obs = obs_freq$ME_fiscro,
                             NY_obs = obs_freq$NY_fiscro,
                             ME_fitted = ME_fiscro_ys_fits$ME_fitted,
                             NY_fitted = NY_fiscro_ys_fits$NY_fitted)


## American Robin -------------------------------------------------
ME_amerob_ys_fits <- lapply(split_df,
                            FUN = \(x) gam(ME_amerob ~ s(week,
                                                         bs = 'cc',
                                                         k = 10),
                                           data = x)) |>
                     lapply(FUN = fitted.values) |>
                     tibble::enframe(name = 'year',
                                     value = 'fitted_value') |>
                     tidyr::unnest(cols = c(fitted_value))

# put fits in a data frame
amerob_ys_fits <- data.frame(year = obs_freq$year,
                             week = obs_freq$week,
                             obs = obs_freq$ME_amerob,
                             fitted = ME_amerob_ys_fits$fitted_value)


## Visualize yearly splines ----------------------------------------------------
# Fish Crows. States are separate.
## Maine
ME_fiscro_ys_plot <- ggplot(fiscro_ys_fits,
                            aes(x = week))+
                     geom_line(aes(y = ME_fitted,
                                   group = year,
                                   col = factor(year)),
                               linewidth = 1)+
                     theme_bw()+
                     theme(plot.title = element_text(size = 14))+
                     scale_color_viridis_d(end = 0.99)+
                     labs(x = 'Week',
                          y = 'Observation Frequency',
                          color = 'Year')
print(ME_fiscro_ys_plot)

## New York
NY_fiscro_ys_plot <- ggplot(fiscro_ys_fits,
                            aes(x = week))+
                     geom_line(aes(y = NY_fitted,
                                   group = year,
                                   col = factor(year)),
                               linewidth = 1)+
                     theme_bw()+
                     theme(plot.title = element_text(size = 14))+
                     scale_color_viridis_d(end = 0.99)+
                     labs(x = 'Week',
                          y = 'Observation Frequency',
                          color = 'Year')
print(NY_fiscro_ys_plot)


# American Robins
ME_amerob_ys_plot <- ggplot(amerob_ys_fits,
                            aes(x = week))+
                     geom_line(aes(y = fitted,
                                   group = year,
                                   col = factor(year)),
                               linewidth = 1)+
                     theme_bw()+
                     theme(plot.title = element_text(size = 14))+
                     scale_color_viridis_d(end = 0.99)+
                     labs(x = 'Week',
                          y = 'Observation Frequency',
                          color = 'Year')
print(ME_amerob_ys_plot)

## Put everything on one spot, using patchwork
design <- '
           #11#
           2222'

top <- ME_fiscro_ys_plot+labs(title = '(a) ME Fish Crows')+
          theme(plot.title = element_text(size = rel(0.75)))
bottom <- NY_fiscro_ys_plot+labs(title = '(b) NY Fish Crows')+
             theme(plot.title = element_text(size = rel(0.75)))+
          ME_amerob_ys_plot+labs(title = '(c) ME American Robins')+
            theme(plot.title = element_text(size = rel(0.75)))+
          plot_layout(widths = c(1,1))

top+bottom+
  plot_layout(guides = 'collect',
              design = design,
              axis_titles = 'collect',
              width = c(2, 4))
