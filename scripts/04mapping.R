# DESCRIPTION ------------------------------------------------------------------
#>
#> This script generates maps of both Fish Crow occurrence and eBird use across
#> the state of Maine.
#>
# ------------------------------------------------------------------------------

# Dependencies ----
# working with data
library(dplyr) # tidy data manipulation
library(arrow)
library(lubridate) # easy to work with dates
library(tidyr) # pivot data
library(here) # reproducible file paths

# spatial/GIS packages
library(terra) # rasters, plotting, etc.
library(rnaturalearth)
library(rnaturalearthhires)

# plotting
library(ggplot2) 
library(tidyterra)
library(viridis) # color-blind friendly color scales
library(patchwork) # composing plots
library(ggspatial) # north arrow and scale bars

source(here('scripts', '00functions.R'))
plot_path <- here('outputs', 'figures')
# Set up data ------------------------------------------------------------------
# eBird data
fiscro <- arrow::open_dataset(here('data', 'parquet')) |>
  mutate(year = year(observation_date),
         month = month(observation_date, 
                       label = TRUE,
                       abbr = FALSE),
         week = week(observation_date)) |>
  dplyr::filter(week < 53, # get rid of extra leap year data
                species_code == 'fiscro',
                state_code == 'US-ME') |>
  dplyr::select(checklist_id, 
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

# Inset map and Maine outline
states <- ne_states(country = c('united states of america', 'canada', 'mexico')) |>
  dplyr::filter(iso_3166_2 != 'US-HI') |>
  dplyr::mutate(study_region = ifelse(iso_3166_2 %in% c('US-ME', 'US-NY'),
                                      TRUE, FALSE)) |>
  vect() |>
  terra::project('epsg:6497') # project for better visual

maine <- states[states$iso_3166_2 == 'US-ME',] |>
  terra::project('epsg:4326')

bbox <- ext(maine)

# eBird ST trends
fiscro_trends <- ebirdst::load_trends('fiscro', 
                                      path = here('data', 'raw', 'ebirdst')) |>
  ebirdst::rasterize_trends() |>
  terra::project('epsg:6497')

# Raster Template
raster_template <- terra::rast(nrows = 50, 
                               ncols = 50,
                               ymin = bbox[3],
                               ymax = bbox[4],
                               xmin = bbox[1],
                               xmax = bbox[2],
                               crs = 'epsg:4326')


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

# Context plots -----------------------------------------------------------------
bbox_plot <- ext(filter(states, study_region)) |>
   vect(crs = crs(states)) |>
  buffer(width = 50000)

context_map <- ggplot()+
  geom_spatvector(data = states)+
  geom_spatraster(data = fiscro_trends, 
                  tidyterra::aes(fill = abd_ppy))+
  scale_fill_viridis(limits = c(-3, 9), na.value = NA)+
  geom_spatvector(data = bbox_plot, col = 'black', fill = NA, lwd = 1)+
  theme_bw()+
  theme(axis.text = element_blank(),
        axis.ticks = element_blank(),
        plot.background = element_rect(fill = NA,
                                       color = NA))+
  labs(fill = 'Estimated Trend \n (% per year)')

states_zoom <- crop(states, bbox_plot)
zoom_map <- ggplot()+
  geom_spatvector(data = crop(states, bbox_plot, ext = TRUE))+
  geom_spatraster(data = crop(fiscro_trends, bbox_plot, ext = TRUE),
                  tidyterra::aes(fill = abd_ppy))+
  scale_fill_viridis(limits = c(-3, 9), na.value = NA)+
  theme_bw()+
  labs(fill = 'Estimated Trend \n (% per year)')+
  theme(axis.text = element_blank(),
        axis.ticks = element_blank(),
        plot.background = element_rect(fill = NA,
                                       color = NA),
        panel.border = element_rect(color = 'black',
                                    linewidth = 2))

overview_map <- context_map+inset_element(zoom_map, 0.5, 0.5, 1, 1.1)+
  plot_layout(guides = 'collect')&theme(legend.position = 'left',
                                        legend.text = element_text(size = 12),
                                        legend.title = element_text(size = 14,
                                                                    margin = margin(b = 24)),
                                        legend.key.size = unit(0.5, 'in'))

ggsave(here(plot_path, 'overview_map.tif'),
       plot = overview_map,
       height = 10,
       width = 10,
       units = 'in',
       dpi = 600)

# Raster plots -----------------------------------------------------------------
plot_years <- c('2012', '2015','2018', '2021', '2024')

## By year
list_plot <- nlist_rast_df_y |>
  dplyr::filter(year %in% plot_years) |>
  ggplot(aes(x = x, y = y, fill = log10(count))) |>
  plot_map(facets = vars(year))+
  labs(fill = expression(log[10](Number~of~lists)))+
  scale_x_continuous(breaks = c(-71, -69, -67))+
  scale_y_continuous(breaks = c(43, 45, 47))+
  theme(legend.position = 'right',
        legend.direction = 'vertical',
        legend.title = element_text(angle = 90,
                                    size = 10),
        legend.title.position = 'left',
        axis.text = element_text(size = 10),
        axis.text.x = element_text(angle = 45),
        axis.title = element_text(size = 12))+
  annotation_north_arrow(style = north_arrow_minimal,
                         location = 'br',
                         height = unit(0.25, 'in'),
                         width = unit(0.2, 'in'),
                         pad_x = unit(0.05, 'in'),
                         which_north = 'true',
                         data = subset(nlist_rast_df_y, year == '2012'))+
  annotation_scale(location = 'tr', 
                   width_hint = 0.1, 
                   height = unit(0.05, 'in'),
                   text_cex = 0.5,
                   style = 'ticks', 
                   pad_x = unit(0.05, 'in'),
                   pad_y = unit(0.05, 'in'),
                   data = subset(nlist_rast_df_y, year == '2012'))


obsfreq_plot <- ggplot(data = dplyr::filter(fiscro_rast_df_y, 
                                            year %in% plot_years),
                       aes(x = x, y = y, fill = ifelse(obs_freq == 0,
                                                       'O.F. = 0',
                                                       NA))) |>
  plot_map(facets = vars(year), continuous = FALSE)+
  ggnewscale::new_scale_fill()+
  geom_raster(data = filter(fiscro_rast_df_y,
                            year %in% plot_years),
              aes(x = x, y = y, fill = log10(obs_freq)))+
  scale_fill_viridis(na.value = NA, option = 'plasma')+
  labs(fill = expression(log[10](O.F.)))+
  scale_x_continuous(breaks = c(-71, -69, -67))+
  scale_y_continuous(breaks = c(43, 45, 47))+
  theme(legend.position = 'right',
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
                         pad_x = unit(0.05, 'in'),
                         data = subset(fiscro_rast_df_y, year == '2012'))+
  annotation_scale(location = 'tr', 
                   width_hint = 0.1, 
                   height = unit(0.05, 'in'),
                   text_cex = 0.5,
                   style = 'ticks', 
                   pad_x = unit(0.05, 'in'),
                   pad_y = unit(0.05, 'in'),
                   data = subset(fiscro_rast_df_y, year == '2012'))

year_map <- list_plot/obsfreq_plot+plot_annotation(tag_levels = 'a',
                                                   tag_prefix = '(',
                                                   tag_suffix = ')')
ggsave(here(plot_path, 'year_map.tif'),
       plot = year_map,
       height = 6,
       width = 10,
       units = 'in',
       dpi = 600)

all_list_plot <- ggplot(data = dplyr::filter(nlist_rast_df_y, 
                                             as.numeric(year) <= 2024),
                        aes(x = x, y = y, fill = log10(count))) |>
  plot_map(facets = vars(year),
           nrow = 2)+
  labs(fill = expression(log[10](Number~of~lists)))+
  scale_x_continuous(breaks = c(-71, -69, -67))+
  scale_y_continuous(breaks = c(43, 45, 47))+
  theme(legend.position = 'right',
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
                         pad_x = unit(0.05, 'in'),
                         data = subset(nlist_rast_df_y, year == '2012'))+
  annotation_scale(location = 'tr', 
                   width_hint = 0.1, 
                   height = unit(0.05, 'in'),
                   text_cex = 0.5,
                   style = 'ticks', 
                   pad_x = unit(0.05, 'in'),
                   pad_y = unit(0.05, 'in'),
                   data = subset(nlist_rast_df_y, year == '2012'))

all_obsfreq_plot <- ggplot(data = dplyr::filter(fiscro_rast_df_y, 
                                                as.numeric(year) <= 2024),
                           aes(x = x, y = y, fill = ifelse(obs_freq == 0,
                                                           'O.F. = 0',
                                                           NA))) |>
  plot_map(facets = vars(year), continuous = FALSE, nrow = 2)+
  ggnewscale::new_scale_fill()+
  geom_raster(data = filter(fiscro_rast_df_y,
                            as.numeric(year) <= 2024),
              aes(x = x, y = y, fill = log10(obs_freq)))+
  scale_fill_viridis(na.value = NA, option = 'plasma')+
  labs(fill = 'log10(O.F.)')+
  scale_x_continuous(breaks = c(-71, -69, -67))+
  scale_y_continuous(breaks = c(43, 45, 47))+
  theme(legend.position = 'right',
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
                         pad_x = unit(0.05, 'in'),
                         data = subset(fiscro_rast_df_y, year == '2012'))+
  annotation_scale(location = 'tr', 
                   width_hint = 0.1, 
                   height = unit(0.05, 'in'),
                   text_cex = 0.5,
                   style = 'ticks', 
                   pad_x = unit(0.05, 'in'),
                   pad_y = unit(0.05, 'in'),
                   data = subset(fiscro_rast_df_y, year == '2012'))

all_years_map <- all_list_plot/all_obsfreq_plot+plot_annotation(tag_levels = 'a',
                                                                tag_prefix = '(',
                                                                tag_suffix = ')')

ggsave(here(plot_path, 'all_years_map.tif'),
       plot = all_years_map,
       height = 10,
       width = 10,
       units = 'in',
       dpi = 600)

month_plot <- ggplot(data = fiscro_rast_df_m,
                     aes(x = x, y = y, fill = ifelse(obs_freq == 0,
                                                     'O.F. = 0',
                                                     NA))) |>
  plot_map(facets = vars(short_month), continuous = FALSE,
           nrow = 3)+
  ggnewscale::new_scale_fill()+
  geom_raster(data = fiscro_rast_df_m,
              aes(x = x, y = y, fill = log10(obs_freq)))+
  scale_fill_viridis(na.value = NA, option = 'plasma')+
  labs(fill = expression(log[10](O.F.)))+
  scale_x_continuous(breaks = c(-71, -69, -67))+
  scale_y_continuous(breaks = c(43, 45, 47))+
  annotation_north_arrow(style = north_arrow_minimal,
                         location = 'br',
                         height = unit(0.25, 'in'),
                         width = unit(0.2, 'in'),
                         pad_x = unit(0.05, 'in'),
                         data = subset(fiscro_rast_df_m, short_month == 'Jan'))+
  annotation_scale(location = 'tr', 
                   width_hint = 0.1, 
                   height = unit(0.05, 'in'),
                   text_cex = 0.5,
                   style = 'ticks', 
                   pad_x = unit(0.05, 'in'),
                   pad_y = unit(0.05, 'in'),
                   data = subset(fiscro_rast_df_m, short_month == 'Jan'))

ggsave(here(plot_path, 'monthly_maps.tif'),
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
