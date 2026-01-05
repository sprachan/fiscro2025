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
library(here) # reproducible file paths

source(here('scripts', '00functions.R'))

fdir <- here('data', 'processed')
pqdir <- here('data', 'parquet')
# Zerofill ---------------------------------------------------------------------
ME_fiscro_zf <- zerofill_wrapper(dir_in = fdir,
                                 species = 'Fish Crow',
                                 state = 'ME')
NY_fiscro_zf <- zerofill_wrapper(dir_in = fdir,
                                 species = 'Fish Crow',
                                 state = 'NY')
ME_amerob_zf <- zerofill_wrapper(dir_in = fdir,
                                 species = 'American Robin',
                                 state = 'ME')
ME_amecro_zf <- zerofill_wrapper(dir_in = fdir,
                                 species = 'American Crow',
                                 state = 'ME')
# Write datasets ---------------------------------------------------------------
write_dataset(ME_fiscro_zf,
              path = pqdir,
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))
write_dataset(NY_fiscro_zf,
              path = pqdir,
              format = 'parquet',
              partitioning = c('species_code',
                             'state_code'))

write_dataset(ME_amerob_zf,
              path = pqdir,
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))

write_dataset(ME_amecro_zf,
              path = pqdir,
              format = 'parquet',
              partitioning = c('species_code',
                               'state_code'))
