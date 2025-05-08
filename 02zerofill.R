# DESCRIPTION ------------------------------------------------------------------
#> This script uses the EBD and SED datasets to produce a "zero-filled",
#> presence-absence dataset for each state and study species. Filtered data
#> to be zero-filled must be in ./filtered_data.
#> Files are written to parquet format in ./parquet_data. This format is highly
#> efficient and speeds downstream processing.

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(arrow) # efficient parquet data manipulation

# Convenience Function ---------------------------------------------------------
# Arguments:
#> * species must be a common name or scientific name.
#> * state must be all-caps two letter state code (e.g., 'ME', 'NY')
zerofill_wrapper <- function(dir_in, species, state){
  code <- ebird_species(species, type = 'code')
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
  
  zf <- auk_zerofill(x = ebd,
                     sampling_events = smp,
                     species = species,
                     collapse = TRUE,
                     unique = TRUE) |>
        mutate(species_code = code,
               observation_count = na_if(observation_count, 'X'),
               observation_count = as.numeric(observation_count),
               effort_distance_km = case_when(protocol_type == 'Stationary' ~ 0,
                                              .default = as.numeric(effort_distance_km))
               ) |>
        select(checklist_id,
               observer_id,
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
        filter(protocol_type %in% c('Stationary', 'Traveling'),
               !is.na(time_observations_started))
}

# Zerofill ---------------------------------------------------------------------
ME_fiscro_zf <- zerofill_wrapper(dir_in = 'filtered_data',
                                 species = 'Fish Crow',
                                 state = 'ME')
NY_fiscro_zf <- zerofill_wrapper(dir_in = 'filtered_data',
                                 species = 'Fish Crow',
                                 state = 'NY')
ME_easpho_zf <- zerofill_wrapper(dir_in = 'filtered_data',
                                 species = 'Eastern Phoebe',
                                 state = 'ME')
ME_amerob_zf <- zerofill_wrapper(dir_in = 'filtered_data',
                                 species = 'American Robin',
                                 state = 'ME')
# Write datasets ---------------------------------------------------------------
write_dataset(ME_fiscro_zf,
              path = 'parquet_data',
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))
write_dataset(NY_fiscro_zf,
              path = 'parquet_data',
              format = 'parquet',
              partitioning = c('species_code',
                             'state_code'))

write_dataset(ME_easpho_zf,
              path = 'parquet_data',
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))

write_dataset(ME_amerob_zf,
              path = 'parquet_data',
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))