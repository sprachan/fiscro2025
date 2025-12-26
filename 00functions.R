# Filtering  -------------------------------------------------------------------
# This is a convenience function because the same filters apply to each
#> raw EBD file
filter_setup <- function(auk_path, duration, distance){
  filters <- auk_path |>
    auk::auk_duration(duration) |>
    auk::auk_distance(distance) |>
    auk::auk_complete()
  return(filters)
}
# Zerofilling ---------------------------------------------------------
# Arguments:
#> * species must be a common name or scientific name.
#> * state must be all-caps two letter state code (e.g., 'ME', 'NY')
zerofill_wrapper <- function(dir_in, species, state){
  code <- auk::ebird_species(species, type = 'code')
  files_in <- list.files(path = dir_in,
                         pattern = paste(state,
                                         code,
                                         sep = '_'),
                         full.names = TRUE)
  print(files_in)
  ebd <- files_in[grepl('ebd', files_in)]
  smp <- files_in[grepl('smp', files_in)]
  print(ebd)
  print(smp)
  
  zf <- auk::auk_zerofill(x = ebd,
                          sampling_events = smp,
                          species = species,
                          collapse = TRUE,
                          unique = TRUE) |>
    dplyr::mutate(species_code = code,
                  observation_count = na_if(observation_count, 'X'),
                  observation_count = as.numeric(observation_count),
                  effort_distance_km = ifelse(protocol_type == 'Stationary',
                                              0,
                                              as.numeric(effort_distance_km))
    ) |>
    dplyr::select(checklist_id,
                  observer_id,
                  locality_id,
                  sampling_event_identifier,
                  species_code,
                  observation_count,
                  species_observed,
                  state_code,
                  latitude,
                  longitude,
                  protocol_type,
                  observation_date,
                  time_observations_started,
                  duration_minutes,
                  effort_distance_km,
                  number_observers,
                  breeding_code,
                  behavior_code,
                  breeding_category) |>
    dplyr::filter(protocol_type %in% c('Stationary', 'Traveling'),
                  !is.na(time_observations_started))
}

# Plotting ---------------------------------------------------------------------
# Custom ggplot theme. 
theme_custom <- function(){
  ggplot2::theme_bw() %+replace%
    ggplot2::theme(
      # plot elements
      plot.background = ggplot2::element_rect(fill = 'white',
                                     color = 'white'),
      
      # panel elements
      panel.border = ggplot2::element_rect(color = 'white',
                                  fill = NA),
      
      # facet elements
      strip.background = ggplot2::element_rect(fill = 'white',
                                      color = 'white'),
      strip.text = ggplot2::element_text(hjust = 0,
                                vjust = 1,
                                margin = margin(l = 0,
                                                b = 1,
                                                t = 1)),
      
      axis.line = ggplot2::element_line(color = 'black'),
      
      # legend elements
      legend.background = ggplot2::element_rect(color = NA,
                                       fill = NA),
      legend.key = ggplot2::element_rect(color = NA,
                                fill = NA)
    )  
}


# Convenience plotting function for maps. Initialize a ggplot object with
#> ggplot(data, aes()) and then use this function for all the rest.
plot_map <- function(ggobj, outline_lwd = 0.75, facets, nrow = 1){
  p <- ggobj+
    geom_sf(data = maine,
            inherit.aes = FALSE,
            fill = 'white',
            lwd = 0)+ # fill in ME background
    geom_raster()+ # raster data
    geom_sf(data = maine,
            inherit.aes = FALSE,
            fill = NA,
            lwd = 0.5,
            color = 'darkgrey')+ # add ME outline
    facet_wrap(facets = facets,
               nrow = nrow)+
    scale_fill_viridis(option = 'plasma',
                       na.value = NA)+
    labs(x = 'Longitude',
         y = 'Latitude')+
    theme_custom()+
    theme(axis.text.x = element_text(angle = 45,
                                     hjust = 1))
}

# Spatial Calculations ---------------------------------------------------------
#  of_rasterize(data, template, by)
# DESCRIPTION: Given data and a raster template, calculate observation frequency 
#> rasters by timescale "by" (either "year" or "month)

of_rasterize <- function(data, template, by = 'year'){
  stopifnot('by must be year or month' = by %in% c('year', 'month'))
  vec <- terra::vect(data, geom = c('longitude', 'latitude'))
  obs_rast <- terra::rasterize(vec,
                               y = template,
                               field = 'species_observed',
                               fun = 'sum',
                               background = NA,
                               by = by)
  list_rast <- terra::rasterize(vec,
                                y = template,
                                fun = 'length',
                                background = NA,
                                by = by)
  of_rast <- obs_rast/list_rast
  if(by == 'year'){
    names(of_rast) <- unique(data$year)
  }else if(by == 'month'){
    names(of_rast) <- unique(data$month)
  }
  return(of_rast)
}


# calc_landcov(buffer, lc_rast)
# DESCRIPTION: Given a buffer (circular neighborhood), calculate percent 
#> landcover for each landcover class present in lc_rast. Optionally add an
#> identifier column to facilitate joining.

calc_landcov <- function(buffer, lc_rast, add_locality = TRUE){
  lc_temp <- terra::crop(lc_rast, buffer) |>
    terra::mask(buffer)
  out <- landscapemetrics::calculate_lsm(landscape = lc_temp, 
                                         level = 'class',
                                         metric = 'pland')
  if(add_locality){
    out$locality_id <- buffer$locality_id
  }
  return(out)
}

# Misc  ------------------------------------------------------------------------
time_to_decimal <- function(time) {
  t <- lubridate::hms(time, quiet = TRUE)
  x <- lubridate::hour(t) + lubridate::minute(t) / 60 + lubridate::second(t) / 3600
  return(x)
}