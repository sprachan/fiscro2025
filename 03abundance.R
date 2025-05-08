# DESCRIPTION ------------------------------------------------------------------
#> This script fits linear regression models to investigate how eBird use has
#> changed over time and how Fish Crow and (control) American Robin abundance
#> have changed over time.
# Functions --------------------------------------------------------------------
# Custom ggplot theme. 
theme_custom <- function(){
  theme_bw() %+replace%
    theme(
      # plot elements
      plot.background = element_rect(fill = 'white',
                                     color = 'white'),
      
      # panel elements
      panel.background = element_rect(fill = 'white'),
      panel.border = element_rect(fill = NA,
                                  color = 'white'),
      
      # facet elements
      strip.background = element_rect(fill = 'white',
                                      color = 'white'),
      strip.text = element_text(hjust = 0,
                                margin = margin(l = 0,
                                                b = 0.1)),
      
      # axis elements
      axis.line = element_line(color = 'black'),
      
      # legend elements
      legend.background = element_rect(color = NA,
                                       fill = NA),
      legend.key = element_rect(color = NA,
                                fill = NA)
    )  
}

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation
library(lubridate) # easy to work with dates

# plotting
library(ggplot2) # pretty, powerful plots
library(viridis) # color-blind friendly color scales

# create arrow pointer to data set
ds <- open_dataset(file.path('.', 'parquet_data'))

# plot path
plot_path <- file.path('.', 'images', 'model_viz')

# Load Data --------------------------------------------------------------------
df <-  mutate(ds, year = year(observation_date)) |>
       filter(year > 2011,
              year <= 2024,
              state_code == 'US-ME') |>
       summarize(.by = c(year, species_code),
                 num_lists = n(),
                 num_birds = sum(observation_count, na.rm = TRUE),
                 obs_freq = sum(species_observed)/num_lists) |>
             dplyr::collect() 
abundance <- tidyr::pivot_wider(df,
                                names_from = species_code,
                                values_from = c(obs_freq, num_birds, num_lists)) |>
             select(year, 
                    obs_freq_fiscro, 
                    obs_freq_amerob, 
                    num_lists_amerob) |>
             rename(num_lists = num_lists_amerob) |>
             arrange(year) |>
             mutate(year_reg = year - 2012) # rescale years to go from 0 -> 12

# Plot all data ----------------------------------------------------------------
## Prep data for plotting
plot_dat <- tidyr::pivot_longer(abundance, 
                                cols = c(obs_freq_fiscro,
                                         obs_freq_amerob,
                                         num_lists),
                                names_to = 'metric',
                                values_to = 'y') |>
             mutate(metric_clean = case_when(metric == 'num_lists' ~ "(c) Checklists",
                                             metric == 'obs_freq_amerob' ~ '(b) American Robin',
                                             metric == 'obs_freq_fiscro' ~ '(a) Fish Crow'),
                    metric_clean = factor(metric_clean, 
                                          levels = c('(a) Fish Crow',
                                                     '(b) American Robin',
                                                     '(c) Checklists'),
                                          ordered = TRUE)) 

## Make a log-scale plot
all_plot <-  ggplot(data = plot_dat, aes(x = year, y = log(y)))+
             geom_point()+
             facet_wrap(facets = vars(metric_clean),
                        scales = 'free_y',
                        nrow = 3)+
             theme_custom()+
             theme(strip.text = element_text(margin = margin(b = 1)))+
             scale_x_continuous(breaks = seq(2012, 2024, by = 2))+
             labs(x = 'Year',
                  y = 'ln(# Checklists) \n ln(Observation Frequency)')
print(all_plot)

## Make a non-log-scale plot
all_plot_exp <- tidyr::pivot_longer(abundance, 
                                    cols = c(obs_freq_fiscro,
                                             obs_freq_amerob,
                                             num_lists),
                                    names_to = 'metric',
                                    values_to = 'y') |>
                mutate(metric_clean = case_when(metric == 'num_lists' ~ "Checklists",
                                                metric == 'obs_freq_amerob' ~ 'American Robin',
                                                metric == 'obs_freq_fiscro' ~ 'Fish Crow'),
                       metric_clean = factor(metric_clean, 
                                             levels = c('Checklists',
                                                        'American Robin',
                                                        'Fish Crow'),
                                             ordered = TRUE)) |>
               ggplot(aes(x = year, y = y))+
               geom_point()+
               facet_wrap(facets = vars(metric_clean),
                          scales = 'free_y',
                          nrow = 3)+
               theme_custom()+
               scale_x_continuous(breaks = seq(2012, 2024, by = 2))+
               labs(x = 'Year',
                    y = '# Checklists) \n Observation Frequency')
print(all_plot_exp)

# Fit simple linear models -----------------------------------------------------
## Fish Crow -----------------------------------------------------
fiscro_lm <- lm(log(obs_freq_fiscro) ~ year_reg, data = abundance)
summary(fiscro_lm)
ci_fiscro <- confint(fiscro_lm)
print(ci_fiscro)

## American Robin ------------------------------------------------
amerob_lm <- lm(log(obs_freq_amerob) ~ year_reg, data = abundance)
summary(amerob_lm)
ci_amerob <- confint(amerob_lm)
print(ci_amerob)

## Checklists ----------------------------------------------------
list_lm <- lm(log(num_lists) ~ year_reg, data = abundance)
summary(list_lm)
ci_list <- confint(list_lm)
print(ci_list)

# Plot lm results --------------------------------------------------------------
## This is log-scale
model_plot <- all_plot+geom_smooth(formula = 'y~x',
                                   method = 'lm',
                                   color = 'red',
                                   fill = rgb(0.8, 0.8, 0.8, 0.25))
print(model_plot)