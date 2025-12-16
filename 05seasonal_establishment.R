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
library(lemon) # facet formatting

# modeling
library(mgcv) # GAMs

# Functions --------------------------------------------------------------------
# Custom ggplot theme. 
theme_custom <- function(){
  theme_bw() %+replace%
    theme(
      # plot elements
      plot.background = element_rect(fill = 'white',
                                     color = 'white'),
      
      # panel elements
      panel.border = element_rect(color = 'white',
                                  fill = NA),
      
      # facet elements
      strip.background = element_rect(fill = 'white',
                                      color = 'white'),
      strip.text = element_text(hjust = 0,
                                vjust = 1,
                                margin = margin(l = 0,
                                                b = 1,
                                                t = 1)),
      
      axis.line = element_line(color = 'black'),
      
      # legend elements
      legend.background = element_rect(color = NA,
                                       fill = NA),
      legend.key = element_rect(color = NA,
                                fill = NA)
    )  
}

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
                             ME_fiscro_obs = obs_freq$ME_fiscro,
                             NY_fiscro_obs = obs_freq$NY_fiscro,
                             ME_fiscro_fitted = ME_fiscro_ys_fits$ME_fitted,
                             NY_fiscro_fitted = NY_fiscro_ys_fits$NY_fitted)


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
                             ME_amerob_obs = obs_freq$ME_amerob,
                             ME_amerob_fitted = ME_amerob_ys_fits$fitted_value)

# Plotting ---------------------------------------------------------------------
plot_df <- full_join(amerob_ys_fits, fiscro_ys_fits,
                     by = join_by(year, week)) |>
           select(year,
                  week,
                  ME_amerob_fitted,
                  ME_fiscro_fitted,
                  NY_fiscro_fitted) |>
           tidyr::pivot_longer(cols = c(ME_amerob_fitted,
                                        ME_fiscro_fitted,
                                        NY_fiscro_fitted),
                               names_to = 'state_species',
                               values_to = 'fitted_value') |>
           mutate(clean_label = case_when(state_species == 'ME_amerob_fitted' ~ '(c) ME American Robins',
                                          state_species == 'ME_fiscro_fitted' ~ '(a) ME Fish Crows',
                                          state_species == 'NY_fiscro_fitted' ~ '(b) NY Fish Crows'),
                  clean_label = factor(clean_label,
                                       levels = c('(a) ME Fish Crows',
                                                  '(b) NY Fish Crows',
                                                  '(c) ME American Robins'),
                                       ordered = TRUE))

seasonal_plot <- ggplot(data = plot_df,
                        aes(x = week))+
                 geom_line(aes(y = fitted_value,
                               group = year,
                               col = factor(year)),
                           lwd = 1)+
                 facet_rep_wrap(facets = vars(clean_label),
                                scales = 'free_y',
                                nrow = 3)+
                 theme_custom()+
                 scale_color_viridis_d(end = 0.99)+
                 labs(y = 'Observation Frequency',
                      x = 'Week',
                      color = 'Year')

seasonal_plot+theme(axis.title = element_text(size = 12),
                    axis.text = element_text(size = 10),
                    strip.text = element_text(size = 12),
                    strip.placement = 'outside')

ggsave('./images/figure4.png',
       plot = last_plot(),
       height = 8,
       width = 6,
       units = 'in',
       dpi = 600)

abs_me <- ggplot(data = fiscro_ys_fits, aes(x = week))+
            geom_point(aes(y = ME_fiscro_obs, 
                           group = year),
                       col = 'black',
                       alpha = 0.5)+
            geom_line(aes(y = ME_fiscro_fitted, 
                          group = year),
                      lwd = 1,
                      col = 'red')+
            facet_rep_wrap(facets = vars(year))+
            theme_custom()+
            labs(x = 'Week',
                 y = 'Observation Frequency',
                 title = 'Maine Fish Crow')
