# DESCRIPTION ------------------------------------------------------------------
#>
#> This script prepares spatial data (NLCD, temperatures) for use
#> in fitting a boosted regression tree for Fish Crow occupancy.
#>
# ------------------------------------------------------------------------------
source('00functions.R')

# NLCD Data --------------------------------------------------------------------
# Read in raw raster, from https://www.mrlc.gov/viewer/
nlcd_raw <- terra::rast(list.files('./raw_data/nlcd/nlcd_2025',
                                   pattern = '.tiff',
                                   full.names = TRUE))
nlcd_cols <- terra::coltab(nlcd_raw)
print(terra::crs(nlcd_raw, describe = TRUE))

# Crop to Maine only
maine_boundary <- usmap::us_map(regions = 'state', include = 'Maine') |>
  terra::vect() |>
  terra::project(terra::crs(nlcd_raw))
maine_nlcd <- terra::crop(nlcd_raw, maine_boundary)
terra::coltab(maine_nlcd) <- nlcd_cols
names(maine_nlcd) <- unlist(lapply(names(nlcd_raw),
                                 substr, start = 20, stop = 23))
print(maine_nlcd)

# define matrix to reclassify NLCD.
# 1 is water, 2 is developed, 3 is barren, 4 is forest, 5 is shrubland, 
#> 7 is herbaceous, 8 is planted/cultivated, 9 is wetlands.
#> lapply keeps things within vector memory limit.
lc_codes <- lapply(maine_nlcd, \(x) unique(terra::values(x))) |> unlist() |>
  unique() |>
  sort()
print(lc_codes) 
# reclassify to just the 10s place (collapse forest types, etc.)
reclass <- lapply(lc_codes, substr, 1, 1) |>
  as.numeric()
class_mat <- cbind(lc_codes, reclass)
nlcd_reclass <- lapply(maine_nlcd,
                       terra::classify, rcl = class_mat)
print(nlcd_reclass)
names(nlcd_reclass) <- names(maine_nlcd)
terra::writeRaster(terra::rast(nlcd_reclass),
                   filename = './filtered_data/sdm/nlcd_reclass_unproj.tif',
                   datatype = 'INT1U',
                   overwrite = TRUE)

nlcd_reclass_proj <- lapply(nlcd_reclass,
                            terra::project, 'epsg:4326', method = 'near')
names(nlcd_reclass_proj) <- names(maine_nlcd)
terra::crs(nlcd_reclass_proj[[1]], describe = TRUE)
terra::writeRaster(terra::rast(nlcd_reclass_proj),
                   filename = './filtered_data/sdm/nlcd_reclass_proj.tif',
                   datatype = 'INT1U',
                   overwrite = TRUE)

# Climate data -----------------------------------------------------------------
# Code adapted from:
# https://www.climatologylab.org/uploads/2/2/1/3/22133936/terraclimate_downloadv2.r

# extent to get data for. CRS has to match terraClimate
bbox <- terra::project(nlcd_reclass$`2011`,
                       terra::crs('epsg:4326'),
                       method = 'near') |>
  terra::ext()
lon_range <- bbox[1:2] |> unname()
lat_range <- bbox[3:4] |> unname()

# temperature and snowfall data
vars <- c('tmin', 'tmax', 'swe')
years <- 2012:2024
clim_data <- data.frame(var = NA,
                        year = NA,
                        mon = NA,
                        lon = NA,
                        lat = NA,
                        value = NA)

url_template <- 'http://thredds.northwestknowledge.net:8080/thredds/dodsC/TERRACLIMATE_ALL/data/TerraClimate_VAR_XXXX.nc'
clim_data <- purrr::map(vars, function(x){
  purrr::map(years, function(y){
    baseurlagg <- stringr::str_replace(url_template, 'VAR', x) |>
      stringr::str_replace('XXXX', as.character(y))
    nc <- RNetCDF::open.nc(baseurlagg)
    lon <- RNetCDF::var.get.nc(nc, 'lon')
    lat <- RNetCDF::var.get.nc(nc, 'lat')

    # get lat and lon indices within specified range
    lat_index <- which(lat>=lat_range[1]&lat<=lat_range[2])
    lon_index <- which(lon>=lon_range[1]&lon<=lon_range[2])

    lat_n <- length(lat_index) # 118
    lon_n <- length(lon_index) # 137
    start <- c(lon_index[1], lat_index[1], 1)
    count <- c(lon_n, lat_n, NA)

    # get array of values lon_n x lat_n x num months
    temp_arr <- RNetCDF::var.get.nc(nc, variable = x,
                                    start = start,
                                    count = count,
                                    unpack = TRUE)

    df <- expand.grid(lon = lon[lon_index],
                      lat = lat[lat_index],
                      mon = 1:12) |>
      dplyr::mutate(value = as.vector(temp_arr),
                    var = x,
                    year = y)
    return(df)
    }) |>
    purrr::list_rbind()
  }
) |>
  purrr::list_rbind()

saveRDS(clim_data, file = file.path('.', 'filtered_data', 'sdm',
                                    'clim_data.RData'))
winter_data <- clim_data  |>
  dplyr::mutate(lon = as.numeric(lon),
                lat = as.numeric(lat)) |>
  tidyr::pivot_wider(names_from = 'var',
                     values_from = 'value') |>
  dplyr::select(lon, lat, tmin, swe, year, mon) |>
  dplyr::filter(mon %in% c(11, 12, 1, 2, 3),
                !is.na(tmin),
                !is.na(swe)) |>
  dplyr::rename(rec_year = year) |>
  # effect year = year value relevant = year after recording year for Nov/Dec
  dplyr::mutate(eff_year = dplyr::case_when(mon == 11|mon==12 ~ rec_year+1,
                                            .default = rec_year)) |>
  dplyr::summarize(.by = c(lon, lat, eff_year),
                   avg_tmin = mean(tmin, na.rm = TRUE),
                   avg_swe = mean(swe, na.rm = TRUE))

tmin_rast <- winter_data |>
  dplyr::select(-avg_swe) |>
  terra::rast('xylz', crs = terra::crs(buffers))
swe_rast <- winter_data |>
  dplyr::select(-avg_tmin) |>
  terra::rast('xylz', crs = terra::crs(buffers))
tmax_rast <- clim_data  |>
  dplyr::mutate(lon = as.numeric(lon),
                lat = as.numeric(lat)) |>
  tidyr::pivot_wider(names_from = 'var',
                     values_from = 'value') |>
  dplyr::select(-tmin, -swe) |>
  dplyr::filter(mon %in% 4:8,
                !is.na(tmax)) |>
  dplyr::summarize(.by = c(lon, lat, year),
                   tmax = mean(tmax, na.rm = TRUE)) |>
  terra::rast('xylz', crs = terra::crs(buffers))


terra::writeRaster(tmin_rast, filename = file.path('filtered_data', 'sdm',
                                                   'tmin_winter.tiff'))
terra::writeRaster(swe_rast, filename = file.path('filtered_data', 'sdm',
                                                  'swe_winter.tiff'))
terra::writeRaster(tmax_rast, filename = file.path('filtered_data', 'sdm',
                                                   'tmax_peak.tiff'))


# Processing for SDM -----------------------------------------------------------
## Unique checklist locations ----
ds <- arrow::open_dataset(file.path('.', 'parquet_data'),
                          format = 'parquet')
list_locations <- dplyr::mutate(ds, year = lubridate::year(observation_date)) |>
  dplyr::filter(state_code == 'US-ME',
                species_code == 'fiscro',
                lubridate::yday(observation_date) >= 105 & 
                  lubridate::yday(observation_date) <= 228) |>
  dplyr::collect() |>
  dplyr::distinct(latitude, longitude, locality_id) |>
  terra::vect(geom = c('longitude', 'latitude'),
              crs = 'EPSG:4326') 

# get 1.5km (somewhat arbitrarily) buffered neighborhoods for each checklist
buffers <- terra::buffer(list_locations, width = 1500) 
nlcd_reclass_buff <- terra::mask(terra::rast(nlcd_reclass_proj), buffers,
                                 touches = T) # smaller size --> runs faster

## Landcover in buffered neighborhoods -----
landcov <- exactextractr::exact_extract(x = nlcd_reclass_buff,
                                        y = sf::st_as_sf(buffers),
                                        fun = 'frac',
                                        append_cols = 'locality_id')

landcov_out <- landcov |>
  tidyr::pivot_longer(cols = -dplyr::any_of('locality_id'),
                      names_to = 'x') |>
  dplyr::mutate(year = substr(x, 8, 11),
                class_num = substr(x, 6, 6),
                lc_class = dplyr::case_when(class_num == 1 ~ 'water',
                                            class_num == 2 ~ 'developed',
                                            class_num == 3 ~ 'barren',
                                            class_num == 4 ~ 'forest',
                                            class_num == 5 ~ 'shrub',
                                            class_num == 7 ~ 'herbaceous',
                                            class_num == 8 ~ 'cultivated',
                                            class_num == 9 ~ 'wetlands')) |>
  dplyr::select(-x, -class_num) |>
  tidyr::pivot_wider(names_from = lc_class,
                     values_from = value,
                     values_fn = mean)

# check for zeroes -- they're all off the coast beyond NLCD coverage
zeroes <- landcov_out[which(apply(landcov_out[,3:10], MARGIN = 1, sum) == 0),]
zeroes_spat <- buffers[buffers$locality_id %in% zeroes$locality_id]
terra::plot(nlcd_reclass_proj$`2012`)
terra::plot(terra::project(maine_boundary,terra::crs(nlcd_reclass_proj[[1]])), add = TRUE)
terra::plot(zeroes_spat, add = TRUE) 

# replace rows where all LCs are 0 with NA
landcov_out[which(apply(landcov_out[,3:10], MARGIN = 1, sum) == 0), 3:10] <- NA

saveRDS(landcov_out, file = file.path('filtered_data', 'sdm', 
                                      'landcover_percents.RData'))

## Climate in buffered neighborhoods ----
clim_vars_buff <- lapply(list(tmin_rast, swe_rast, tmax_rast), \(x)
                         terra::mask(x, buffers,
                                     touches = T))

clim <- lapply(clim_vars_buff, \(x)
               exactextractr::exact_extract(x = x,
                                            y = sf::st_as_sf(buffers),
                                            fun = 'mean',
                                            append_cols = 'locality_id'))

temp <- lapply(clim, function(x){
  x |>
    tidyr::pivot_longer(cols = -dplyr::any_of('locality_id'),
                        names_to = 'y') |>
    dplyr::mutate(year = substr(y, 6, 9)) |>
    dplyr::select(-y)
})

tmin <- temp$tmin |> dplyr::rename('tmin' = value)
swe <- temp$swe |> dplyr::rename('swe' = value)
tmax <- temp$tmax |> dplyr::rename('tmax' = value)

clim_out <- dplyr::full_join(tmin, swe, by = dplyr::join_by(locality_id, year)) |>
  dplyr::full_join(tmax, by = dplyr::join_by(locality_id, year))

saveRDS(clim_out, file = file.path('filtered_data', 'sdm', 
                                      'climate_localities.RData'))
