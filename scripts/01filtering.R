# DESCRIPTION ------------------------------------------------------------------
#> This script filters raw eBird data (EBD and SED) downloaded from the eBird 
#> data request portal. Raw data must be in a directory called "raw_data".
#> Filtered data will be written to ./filtered_data.
#> Getting filenames assumes that original downloaded filenames were not changed.

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation
library(here) # reproducible file paths
source(here('scripts', '00functions.R'))

# Directories and file paths ---------------------------------------------------
ebd_dir <- here('data', 'raw')
out_dir <- here('data', 'processed')
auk_set_ebd_path(ebd_dir, overwrite = TRUE)
ebd_paths <- list.files(path = ebd_dir, 
                        pattern = 'ebd_US',
                        recursive = TRUE,
                        include.dirs = FALSE,
                        full.names = TRUE)
print(ebd_paths)

ME_fiscro <- ebd_paths[grepl('ME_fiscro', ebd_paths)] # sampling always element 1
NY_fiscro <- ebd_paths[grepl('NY_fiscro', ebd_paths)]
ME_amecro <- ebd_paths[grepl('ME_amecro', ebd_paths)]
ME_amerob <- ebd_paths[grepl('ME_amerob', ebd_paths)]

# Filter -----------------------------------------------------------------------
duration <- c(5, 180) # 5 minutes to 3 hours
distance <- c(0, 5) # 0 to 5km

ME_fiscro_filter <- filter_setup(auk_ebd(file = ME_fiscro[2],
                                         file_sampling = ME_fiscro[1]),
                                 duration = duration,
                                 distance = distance) |>
                    auk_filter(file = here(out_dir,
                                           'ME_fiscro_ebd.txt'),
                               file_sampling = here(out_dir,
                                                    'ME_fiscro_smp.txt'),
                               overwrite = TRUE)
NY_fiscro_filter <- filter_setup(auk_ebd(file = NY_fiscro[2],
                                         file_sampling = NY_fiscro[1]),
                                 duration = duration,
                                 distance = distance) |>
                    auk_filter(file = here(out_dir,
                                           'NY_fiscro_ebd.txt'),
                               file_sampling = here(out_dir,
                                                    'NY_fiscro_smp.txt'),
                               overwrite = TRUE)
ME_amerob_filter <- filter_setup(auk_ebd(file = ME_amerob[2],
                                         file_sampling = ME_amerob[1]),
                                 duration = duration,
                                 distance = distance) |>
                     auk_filter(file = here(out_dir,
                                            'ME_amerob_ebd.txt'),
                                file_sampling = here(out_dir,
                                                     'ME_amerob_smp.txt'),
                                overwrite = TRUE)
ME_amecro_filter <- filter_setup(auk_ebd(file = ME_amecro[2],
                                         file_sampling = ME_amecro[1]),
                                 duration = duration,
                                 distance = distance) |>
  auk_filter(file = here(out_dir,
                         'ME_amecro_ebd.txt'),
             file_sampling = here(out_dir,
                                  'ME_amecro_smp.txt'),
             overwrite = TRUE)
