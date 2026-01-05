# DESCRIPTION ------------------------------------------------------------------
#>
#> This script generates maps of both Fish Crow occurrence and eBird use across
#> the state of Maine.
#>
# ------------------------------------------------------------------------------

# Dependencies ----
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation
library(lubridate) # easy to work with dates
library(tidyr) # pivot data
library(here)

# spatial/GIS packages
library(terra) # rasters, plotting, etc.
library(sf) # easily work with line features
library(usmap) # state outlines

# plotting
library(ggplot2) # pretty, powerful plots
library(viridis) # color-blind friendly color scales
library(patchwork) # composing plots
library(ggspatial) # north arrow and scale bars

source(here('scripts', '00functions.R'))
plot_path <- here('outputs', 'figures')
# Set up data ------------------------------------------------------------------
# eBird data
fiscro <- open_dataset(here('data', 'parquet')) |>
          mutate(year = year(observation_date),
                 month = month(observation_date, 
                               label = TRUE,
                               abbr = FALSE),
                 week = week(observation_date)) |>
          filter(week < 53, # get rid of extra leap year data
                 species_code == 'fiscro',
                 state_code == 'US-ME') |>
          select(checklist_id, 
                 observer_id, 
                 species_observed,
                 latitude, 
                 longitude, 
                 observation_date, 
                 year, 
                 month, 
                 week,
                 species_code) 
dat <- arrange(fiscro, year) |> 
  collect()

# Raster Template
raster_template <- terra::rast(nrows = 50, 
                               ncols = 50,
                               ymin = 42.5,
                               ymax = 47.5,
                               xmin = -71.5,
                               xmax = -66.5)
# Maine outline
states <- usmap::us_map()
maine <- states[states$abbr == 'ME',]
maine <- st_as_sf(maine) |> st_transform(crs = crs(raster_template))

# Calculate rasters ------------------------------------------------------------
# yearly observation frequency
fiscro_rasts_y <- of_rasterize(dat, template = raster_template) 

# monthly observation frequency
fiscro_rasts_m <- arrange(fiscro, month) |>
                  collect() |>
                  of_rasterize(template = raster_template,
                               by = 'month')
# Number of checklists
nlist_rasts_y <- vect(dat,
                      geom = c('longitude', 'latitude')) |>
                  rasterize(y = raster_template,
                            fun = 'length',
                            by = 'year')

names(nlist_rasts_y) <- unique(dat$year)

# Make raster dataframes for more flexible plotting ----------------------------
fiscro_rast_df_y <- as.data.frame(fiscro_rasts_y, 
                                xy = TRUE,
                                na.rm = FALSE) |>
                    pivot_longer(cols = c(-x, -y),
                                 names_to = 'year',
                                 values_to = 'obs_freq')

nlist_rast_df_y <- as.data.frame(nlist_rasts_y,
                                 xy = TRUE,
                                 na.rm = FALSE) |>
                    pivot_longer(cols = c(-x, -y),
                                 names_to = 'year',
                                 values_to = 'count')

fiscro_rast_df_m <- as.data.frame(fiscro_rasts_m,
                                  xy = TRUE,
                                  na.rm = FALSE) |>
                    pivot_longer(cols = c(-x, -y),
                                 names_to = 'month',
                                 values_to = 'obs_freq')

fiscro_rast_df_m$month <- factor(fiscro_rast_df_m$month,
                                 levels = month.name)

fiscro_rast_df_m$short_month <- lapply(fiscro_rast_df_m$month,
                                       FUN = substr, 1, 3) |>
                                 factor(levels = month.abb)

# Raster plots -----------------------------------------------------------------
list_plot <- ggplot(data = filter(nlist_rast_df_y,
                                  year %in% c('2012', 
                                              '2015',
                                              '2018', 
                                              '2021',
                                              '2024')),
                    aes(x = x, y = y, fill = log(count))) |>
             plot_map(facets = vars(year))+
             labs(fill = 'log(# lists)',
                  title = '(a) eBird checklists')+
             scale_x_continuous(breaks = c(-71, -69, -67))+
             scale_y_continuous(breaks = c(43, 45, 47))+
             theme(legend.position = 'left',
                   legend.direction = 'vertical',
                   legend.title = element_text(angle = 90,
                                               size = 10),
                   legend.title.position = 'left',
                   axis.text = element_text(size = 10),
                   axis.text.x = element_text(angle = 45),
                   axis.title = element_text(size = 12),
                   title = element_text(size = 12))+
              annotation_north_arrow(style = north_arrow_minimal,
                                     location = 'br',
                                     height = unit(0.25, 'in'),
                                     width = unit(0.2, 'in'),
                                     pad_x = unit(0.05, 'in'))+
              annotation_scale(location = 'tr', 
                               width_hint = 0.1, 
                               height = unit(0.05, 'in'),
                               text_cex = 0.5,
                               style = 'ticks', 
                               pad_x = unit(0.05, 'in'),
                               pad_y = unit(0.05, 'in'))

obsfreq_plot <- ggplot(data = filter(fiscro_rast_df_y,
                                     year %in% c('2012', 
                                                 '2015',
                                                 '2018', 
                                                 '2021',
                                                 '2024')), 
                       aes(x = x, y = y, fill = log10(obs_freq+1e-3))) |>
                plot_map(facets = vars(year))+
                labs(fill = 'log10(O.F. + 0.001)',
                     title = '(b) Fish Crow Observation Frequency')+
                scale_x_continuous(breaks = c(-71, -69, -67))+
                scale_y_continuous(breaks = c(43, 45, 47))+
                theme(legend.position = 'left',
                      legend.direction = 'vertical',
                      legend.title = element_text(angle = 90,
                                                  size = 10),
                      legend.title.position = 'left',
                      axis.text = element_text(size = 10),
                      axis.text.x = element_text(angle = 45),
                      axis.title = element_text(size = 12),
                      title = element_text(size = 12))+
                annotation_north_arrow(style = north_arrow_minimal,
                                       location = 'br',
                                       height = unit(0.25, 'in'),
                                       width = unit(0.2, 'in'),
                                       pad_x = unit(0.05, 'in'))+
                annotation_scale(location = 'tr', 
                                 width_hint = 0.1, 
                                 height = unit(0.05, 'in'),
                                 text_cex = 0.5,
                                 style = 'ticks', 
                                 pad_x = unit(0.05, 'in'),
                                 pad_y = unit(0.05, 'in'))

ggsave(here(plot_path, 'year_map.png'),
       plot = list_plot/obsfreq_plot,
       height = 6,
       width = 10,
       units = 'in',
       dpi = 600)

all_list_plot <- ggplot(data = nlist_rast_df_y,
                        aes(x = x, y = y, fill = log(count))) |>
                  plot_map(facets = vars(year),
                           nrow = 2)+
                  labs(fill = 'log(# lists)',
                       title = '(a) eBird checklists')+
                  scale_x_continuous(breaks = c(-71, -69, -67))+
                  scale_y_continuous(breaks = c(43, 45, 47))+
                  theme(legend.position = 'left',
                        legend.direction = 'vertical',
                        legend.title = element_text(angle = 90,
                                                    size = 10),
                        legend.title.position = 'left',
                        axis.text = element_text(size = 10),
                        axis.text.x = element_text(angle = 90),
                        axis.title = element_text(size = 12),
                        title = element_text(size = 12))+
                annotation_north_arrow(style = north_arrow_minimal,
                                       location = 'br',
                                       height = unit(0.25, 'in'),
                                       width = unit(0.2, 'in'),
                                       pad_x = unit(0.05, 'in'))+
                annotation_scale(location = 'tr', 
                                 width_hint = 0.1, 
                                 height = unit(0.05, 'in'),
                                 text_cex = 0.5,
                                 style = 'ticks', 
                                 pad_x = unit(0.05, 'in'),
                                 pad_y = unit(0.05, 'in'))

all_obsfreq_plot <- ggplot(data = fiscro_rast_df_y,
                           aes(x = x, y = y, fill = log10(obs_freq+1e-3))) |>
                    plot_map(facets = vars(year),
                             nrow = 2)+
                    labs(fill = 'log10(O.F. + 0.001)',
                         title = '(b) Fish Crow Observation Frequency')+
                    scale_x_continuous(breaks = c(-71, -69, -67))+
                    scale_y_continuous(breaks = c(43, 45, 47))+
                    theme(legend.position = 'left',
                          legend.direction = 'vertical',
                          legend.title = element_text(angle = 90,
                                                      size = 10),
                          legend.title.position = 'left',
                          axis.text = element_text(size = 10),
                          axis.text.x = element_text(angle = 90),
                          axis.title = element_text(size = 12),
                          title = element_text(size = 12))+
                    annotation_north_arrow(style = north_arrow_minimal,
                                           location = 'br',
                                           height = unit(0.25, 'in'),
                                           width = unit(0.2, 'in'),
                                           pad_x = unit(0.05, 'in'))+
                    annotation_scale(location = 'tr', 
                                     width_hint = 0.1, 
                                     height = unit(0.05, 'in'),
                                     text_cex = 0.5,
                                     style = 'ticks', 
                                     pad_x = unit(0.05, 'in'),
                                     pad_y = unit(0.05, 'in'))


ggsave(here(plot_path, 'all_years_map.png'),
  './images/figureS1.png',
       plot = all_list_plot/all_obsfreq_plot,
       height = 10,
       width = 10,
       units = 'in',
       dpi = 600)

month_plot <- ggplot(data = fiscro_rast_df_m,
                     aes(x = x, y = y, fill = log10(obs_freq+0.001))) |>
              plot_map(facets = vars(short_month),
                       nrow = 3)+
              labs(fill = 'log10(O.F. + 0.001)')+
              scale_x_continuous(breaks = c(-71, -69, -67))+
              scale_y_continuous(breaks = c(43, 45, 47))+
              theme(legend.position = 'bottom')+
              annotation_north_arrow(style = north_arrow_minimal,
                                     location = 'br',
                                     height = unit(0.25, 'in'),
                                     width = unit(0.2, 'in'),
                                     pad_x = unit(0.05, 'in'))+
              annotation_scale(location = 'tr', 
                               width_hint = 0.1, 
                               height = unit(0.05, 'in'),
                               text_cex = 0.5,
                               style = 'ticks', 
                               pad_x = unit(0.05, 'in'),
                               pad_y = unit(0.05, 'in'))
ggsave(here(plot_path, 'monthly_maps.png'),
       plot = month_plot,
       height = 8,
       width = 8,
       units = 'in',
       dpi = 600)

year_plot <- ggplot(data = fiscro_rast_df_y,
                    aes(x = x, y = y, fill = log(obs_freq+0.001))) |>
             plot_map(facets = vars(year),
                      nrow = 3)+
             labs(fill = 'ln(O.F. + 1e-3)')+
             theme(axis.text = element_text(size = rel(0.5)))
print(year_plot)
