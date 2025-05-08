# DESCRIPTION ------------------------------------------------------------------
#> This script filters raw eBird data (EBD and SED) downloaded from the eBird 
#> data request portal. Raw data must be in a directory called "raw_data".
#> Filtered data will be written to ./filtered_data.
#> Getting filenames assumes that original downloaded filenames were not changed.

# Dependencies -----------------------------------------------------------------
# working with data
library(auk) # work with eBird data
library(dplyr) # tidy data manipulation

# Filtering Function -----------------------------------------------------------
# This is a convenience function because the same filters apply to each
#> raw EBD file
filter_setup <- function(auk_path, duration, distance){
  filters <- auk_path |>
             auk_duration(duration) |>
             auk_distance(distance) |>
             auk_complete()
  return(filters)
}

# Directories and file paths ---------------------------------------------------
ebd_dir <- './raw_data'
out_dir <- 'filtered_data'
auk_set_ebd_path(ebd_dir, overwrite = TRUE)
ebd_paths <- list.files(path = ebd_dir, 
                        pattern = 'ebd_US',
                        recursive = TRUE)
print(ebd_paths)

ME_fiscro <- ebd_paths[grepl('ME_fiscro', ebd_paths)]
NY_fiscro <- ebd_paths[grepl('NY_fiscro', ebd_paths)]
ME_easpho <- ebd_paths[grepl('ME_easpho', ebd_paths)]
ME_amerob <- ebd_paths[grepl('ME_amerob', ebd_paths)]

# Filter -----------------------------------------------------------------------
duration <- c(5, 180) # 5 minutes to 3 hours
distance <- c(0, 5) # 0 to 5km

ME_fiscro_filter <- filter_setup(auk_ebd(file = ME_fiscro[2],
                                         file_sampling = ME_fiscro[1]),
                                 duration = duration,
                                 distance = distance) |>
                    auk_filter(file = file.path(out_dir,
                                                'ME_fiscro_ebd.txt'),
                               file_sampling = file.path(out_dir,
                                                         'ME_fiscro_smp.txt'),
                               overwrite = TRUE)
NY_fiscro_filter <- filter_setup(auk_ebd(file = NY_fiscro[2],
                                         file_sampling = NY_fiscro[1]),
                                 duration = duration,
                                 distance = distance) |>
                    auk_filter(file = file.path(out_dir,
                                                'NY_fiscro_ebd.txt'),
                               file_sampling = file.path(out_dir,
                                                         'NY_fiscro_smp.txt'))

ME_easpho_filter <- filter_setup(auk_ebd(file = ME_easpho[2],
                                         file_sampling = ME_easpho[1]),
                                 duration = duration,
                                 distance = distance) |>
                    auk_filter(file = file.path(out_dir,
                                                'ME_easpho_ebd.txt'),
                               file_sampling = file.path(out_dir,
                                                        'ME_easpho_smp.txt'))
ME_amerob_filter <- filter_setup(auk_ebd(file = ME_amerob[2],
                                         file_sampling = ME_amerob[1]),
                                 duration = duration,
                                 distance = distance) |>
                     auk_filter(file = file.path(out_dir,
                                                 'ME_amerob_ebd.txt'),
                                file_sampling = file.path(out_dir,
                                                          'ME_amerob_smp.txt'))