library(here)
library(dplyr)
library(ggplot2)
library(lubridate)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggrepel)
library(tidync)
library(ncdf4)
library(sp)

source(here("src", "functions.R"))

# Read in the station and set country name ---------------------------------------
country <- "zambia"
#zambia <- readRDS(here("data", "station", "cleaned", "zambia_1979_update_qc.RDS"))
country_metadata <- readxl::read_excel(here("data", "station", "processed", paste0(country, "_metadata.xlsx")))

#names(country_metadata) <- c("station", "longitude", "latitude")

# station location check --------------------------------------------------
zambia_sf <- ne_countries(country = "Zambia", returnclass = "sf")
ggplot(zambia_sf) + 
  geom_sf() +
  geom_point(data = country_metadata, aes(x = longitude, y = latitude)) +
  geom_text_repel(data = country_metadata, aes(x = longitude, y = latitude, label = station))


# CHIRPS Import -----------------------------------------------------------

files <- list.files("D:/CHIRPS", pattern = "chirps-v3.0.sat.", full.names = TRUE)

nc <- nc_open(files[1])
stopifnot(min(nc$dim$X$vals) < min(country_metadata$longitude))
stopifnot(max(nc$dim$X$vals) > max(country_metadata$longitude))
stopifnot(min(nc$dim$Y$vals) < min(country_metadata$latitude))
stopifnot(max(nc$dim$Y$vals) > max(country_metadata$latitude))
xs <- nc$dim$X$vals
ys <- nc$dim$Y$vals
resx <- xs[2] - xs[1]
resy <- ys[2] - ys[1]
max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
xy_points <- expand.grid(xs, ys)
xy_extract <- closest_point(points = xy_points, 
                            target = country_metadata %>% select(longitude, latitude))
xy_extract$station <- country_metadata$station
xy_extract$req_longitude <- country_metadata$longitude
xy_extract$req_latitude <- country_metadata$latitude
xy_extract$dist <- apply(xy_extract, 1, function(r) {
  sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
                as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
}
)
stopifnot(all(xy_extract$dist <= max_dist))
print(nc$dim$`T`$units)
nc_close(nc)

chirps_dfs <- list()
pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
count <- 0
for(f in files) {
  for(i in seq_len(nrow(xy_extract))) {
    df <- tidync(f) %>%
      hyper_filter(X = X == xy_extract[i, 1], 
                   Y = Y == xy_extract[i, 2]) %>%
      hyper_tibble()
    df$station <- xy_extract$station[i]
    df$req_latitude <- xy_extract$req_latitude[i]
    df$req_longitude <- xy_extract$req_longitude[i]
    df$dist <- xy_extract$dist[i]
    chirps_dfs[[length(chirps_dfs) + 1]] <- df
    count <- count + 1
    setTxtProgressBar(pb, count)
  }
}
zambia_chirps <- bind_rows(chirps_dfs) %>%
  mutate(date = as.Date(`T`, origin = structure(-2440588, class = "Date")))

zambia_chirps <- zambia_chirps %>% select(station, date, chirps_rain = prcp)

saveRDS(zambia_chirps, here("data", "station", "cleaned", paste0(country, "_chirps.RDS")))

#zambia <- left_join(zambia, zambia_chirps, by = c("station", "date"))

# ERA5 Import -------------------------------------------------------------

files <- list.files("D:/era5", pattern = "africa-total_precipitation", full.names = TRUE)

nc <- nc_open(files[1])
stopifnot(min(nc$dim$longitude$vals) < min(country_metadata$longitude))
stopifnot(max(nc$dim$longitude$vals) > max(country_metadata$longitude))
stopifnot(min(nc$dim$latitude$vals) < min(country_metadata$latitude))
stopifnot(max(nc$dim$latitude$vals) > max(country_metadata$latitude))
xs <- nc$dim$longitude$vals
ys <- nc$dim$latitude$vals
resx <- xs[2] - xs[1]
resy <- ys[2] - ys[1]
max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
xy_points <- expand.grid(xs, ys)
xy_extract <- closest_point(points = xy_points, 
                            target = country_metadata %>% select(longitude, latitude))
xy_extract$station <- country_metadata$station
xy_extract$req_longitude <- country_metadata$longitude
xy_extract$req_latitude <- country_metadata$latitude
xy_extract$dist <- apply(xy_extract, 1, function(r) {
  sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
                as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
}
)
stopifnot(all(xy_extract$dist <= max_dist))
print(nc$dim$time$units)
nc_close(nc)

era5_dfs <- list()
pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
count <- 0
for(f in files) {
  for(i in seq_len(nrow(xy_extract))) {
    df <- tidync(f) %>%
      hyper_filter(longitude = longitude == xy_extract[i, 1], 
                   latitude = latitude == xy_extract[i, 2]) %>%
      hyper_tibble()
    df$station <- xy_extract$station[i]
    df$req_longitude <- xy_extract$req_longitude[i]
    df$req_latitude <- xy_extract$req_latitude[i]
    df$dist <- xy_extract$dist[i]
    era5_dfs[[length(era5_dfs) + 1]] <- df
    count <- count + 1
    setTxtProgressBar(pb, count)
  }
}
zambia_era5 <- bind_rows(era5_dfs) %>%
  mutate(date_time = as.POSIXct(time * 60 * 60,
                                origin = as.POSIXct("1900/01/01 00:00:00"), tz = "GMT"),
         date = as.Date(date_time),
         # Using UTC +6 as the standard starting day time used by other products.
         # The value at 7am is for the period 6am-7am therefore 7am is the first recording.
         # This is equivalent to 8am rain recording time in Zambia, (Zambia time is UTC + 2)
         tp_lead_7 = dplyr::lead(tp, 7)) %>%
  group_by(station, date) %>%
  summarise(tp = sum(tp_lead_7) * 1000)

zambia_era5 <- zambia_era5 %>% select(station, date, era5_rain = tp)

saveRDS(zambia_era5, here("data", "station", "cleaned", paste0(country, "_era5.RDS")))

#zambia <- left_join(zambia, zambia_era5, by = c("station", "date"))



# IMERG Import ------------------------------------------------------------

files <- list.files("D:/IMERG", pattern = "IMERG_daily_late_", full.names = TRUE)

nc <- nc_open(files[1])
stopifnot(min(nc$dim$lon$vals) < min(country_metadata$longitude))
stopifnot(max(nc$dim$lon$vals) > max(country_metadata$longitude))
stopifnot(min(nc$dim$lat$vals) < min(country_metadata$latitude))
stopifnot(max(nc$dim$lat$vals) > max(country_metadata$latitude))
xs <- nc$dim$lon$vals
ys <- nc$dim$lat$vals
resx <- xs[2] - xs[1]
resy <- ys[2] - ys[1]
max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
xy_points <- expand.grid(xs, ys)
xy_extract <- closest_point(points = xy_points, 
                            target = country_metadata %>% select(longitude, latitude))
xy_extract$station <- country_metadata$station
xy_extract$req_longitude <- country_metadata$longitude
xy_extract$req_latitude <- country_metadata$latitude
xy_extract$dist <- apply(xy_extract, 1, function(r) {
  sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
                as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
}
)
stopifnot(all(xy_extract$dist <= max_dist))
print(nc$dim$time$units)
nc_close(nc)

imerg_dfs <- list()
pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
count <- 0
for(f in files) {
  for(i in seq_len(nrow(xy_extract))) {
    
    nc <- nc_open(f)
    time_vals <- nc$dim$time$vals
    nc_close(nc)
    
    df <- tidync(f) %>%
      hyper_filter(lon = lon == xy_extract[i, 1], 
                   lat = lat == xy_extract[i, 2]) %>%
      hyper_tibble()
    
    df$time <- time_vals
    df$date <- as.Date("1980-01-06") + time_vals
    df$station <- xy_extract$station[i]
    df$req_longitude <- xy_extract$req_longitude[i]
    df$req_latitude <- xy_extract$req_latitude[i]
    df$dist <- xy_extract$dist[i]
    imerg_dfs[[length(imerg_dfs) + 1]] <- df
    count <- count + 1
    setTxtProgressBar(pb, count)
  }
}
zambia_imerg <- bind_rows(imerg_dfs)

# get station
country_metadata_name <- country_metadata %>% dplyr::select(c(station, req_latitude = latitude, req_longitude = longitude))
zambia_imerg <- full_join(zambia_imerg, country_metadata_name)

zambia_imerg <- zambia_imerg %>% select(station, date, imerg_rain = precipitation)

saveRDS(zambia_imerg, here("data", "station", "cleaned", paste0(country, "_imerg.RDS")))

#zambia <- left_join(zambia, zambia_imerg, by = c("station", "date"))

# RFE2 Import -------------------------------------------------------------

files <- list.files("C:/Users/lclem/Downloads/RFE_daily", pattern = "rfe2.0", full.names = TRUE)

nc <- nc_open(files[1])
stopifnot(min(nc$dim$lon$vals) < min(country_metadata$longitude))
stopifnot(max(nc$dim$lon$vals) > max(country_metadata$longitude))
stopifnot(min(nc$dim$lat$vals) < min(country_metadata$latitude))
stopifnot(max(nc$dim$lat$vals) > max(country_metadata$latitude))
xs <- nc$dim$lon$vals
ys <- nc$dim$lat$vals
resx <- xs[2] - xs[1]
resy <- ys[2] - ys[1]
max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
xy_points <- expand.grid(xs, ys)
xy_extract <- closest_point(points = xy_points, 
                            target = country_metadata %>% select(longitude, latitude))
xy_extract$station <- country_metadata$station
xy_extract$req_longitude <- country_metadata$longitude
xy_extract$req_latitude <- country_metadata$latitude
xy_extract$dist <- apply(xy_extract, 1, function(r) {
  sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
                as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
}
)
stopifnot(all(xy_extract$dist <= max_dist))
print(nc$dim$`T`$units)
nc_close(nc)

rfe2_dfs <- list()
pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
count <- 0
for(f in files) {
  for(i in seq_len(nrow(xy_extract))) {
    
    nc <- nc_open(f)
    time_vals <- nc$dim$time$vals
    time_origin <- sub("days since ", "", nc$dim$time$units)  # extracts "1980-01-06 00:00:00Z"
    nc_close(nc)
    
    # Find the nearest index for lon and lat
    lon_idx <- which.min(abs(nc$dim$lon$vals - xy_extract[i, 1]))
    lat_idx <- which.min(abs(nc$dim$lat$vals - xy_extract[i, 2]))
    
    df <- tidync(f) %>%
      hyper_filter(lon = index == lon_idx,
                   lat = index == lat_idx) %>%
      hyper_tibble()
    
    df$time <- time_vals
    df$date <- as.Date(time_origin) + time_vals
    
    df$station <- xy_extract$station[i]
    df$req_latitude <- xy_extract$req_latitude[i]
    df$req_longitude <- xy_extract$req_longitude[i]
    df$dist <- xy_extract$dist[i]
    rfe2_dfs[[length(rfe2_dfs) + 1]] <- df
    count <- count + 1
    setTxtProgressBar(pb, count)
  }
}

zambia_rfe2 <- bind_rows(rfe2_dfs)

zambia_rfe2 <- zambia_rfe2 %>% select(station, date, rfe2_rain = est_prcp)

#zambia <- left_join(zambia, zambia_rfe2, by = c("station", "date"))

saveRDS(zambia_rfe2, here("data", "station", "cleaned", paste0(country, "_rfe2.RDS")))

# TAMSAT 3.1 Import -------------------------------------------------------
files <- list.files("D:/TAMSAT_daily", pattern = "rfe", full.names = TRUE)

nc <- nc_open(files[1])
stopifnot(min(nc$dim$lon$vals) < min(country_metadata$longitude))
stopifnot(max(nc$dim$lon$vals) > max(country_metadata$longitude))
stopifnot(min(nc$dim$lat$vals) < min(country_metadata$latitude))
stopifnot(max(nc$dim$lat$vals) > max(country_metadata$latitude))
xs <- nc$dim$lon$vals
ys <- nc$dim$lat$vals
resx <- xs[2] - xs[1]
resy <- ys[2] - ys[1]
max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
xy_points <- expand.grid(xs, ys)
xy_extract <- closest_point(points = xy_points, 
                            target = country_metadata %>% select(longitude, latitude))
xy_extract$station <- country_metadata$station_id
xy_extract$req_longitude <- country_metadata$longitude
xy_extract$req_latitude <- country_metadata$latitude
xy_extract$dist <- apply(xy_extract, 1, function(r) {
  sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
                as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
}
)
stopifnot(all(xy_extract$dist <= max_dist))
print(nc$dim$time$units)
nc_close(nc)

tamsat_dfs <- list()
pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
count <- 0
for(f in files) {
  print(f)
  nc <- nc_open(f)
  df <- tidync(f) 
  for(i in seq_len(nrow(xy_extract))) {
    
    nc <- nc_open(f)
    time_vals <- nc$dim$time$vals
    time_origin <- sub("days since ", "", nc$dim$time$units)  # extracts "1980-01-06 00:00:00Z"
    nc_close(nc)
    
    # Find the nearest index for lon and lat
    lon_idx <- which.min(abs(nc$dim$lon$vals - xy_extract[i, 1]))
    lat_idx <- which.min(abs(nc$dim$lat$vals - xy_extract[i, 2]))
    
    df_tmp <- tidync(f) %>%
      hyper_filter(lon = index == lon_idx,
                   lat = index == lat_idx) %>%
      hyper_tibble()
    
    df_tmp$time <- time_vals
    df_tmp$date <- as.Date(time_origin) + time_vals
    
    df_tmp$station <- xy_extract$station[i]
    df_tmp$req_longitude <- xy_extract$req_longitude[i]
    df_tmp$req_latitude <- xy_extract$req_latitude[i]
    df_tmp$dist <- xy_extract$dist[i]
    tamsat_dfs[[length(tamsat_dfs) + 1]] <- df_tmp
    count <- count + 1
    setTxtProgressBar(pb, count)
  }
}
zambia_tamsat <- bind_rows(tamsat_dfs)

zambia_tamsat <- zambia_tamsat %>% select(station, date, tamsat_rain = rfe_filled)

saveRDS(zambia_tamsat, here("data", "station", "cleaned", paste0(country, "_tamsat.RDS")))

#zambia <- left_join(zambia, zambia_tamsat, by = c("station", "date"))

# TAMSAT 3 Import ---------------------------------------------------------

# files <- list.files("D:/data/tamsat", full.names = TRUE)
# 
# nc <- nc_open(files[1])
# stopifnot(min(nc$dim$lon$vals) < min(country_metadata$longitude))
# stopifnot(max(nc$dim$lon$vals) > max(country_metadata$longitude))
# stopifnot(min(nc$dim$lat$vals) < min(country_metadata$latitude))
# stopifnot(max(nc$dim$lat$vals) > max(country_metadata$latitude))
# xs <- nc$dim$lon$vals
# ys <- nc$dim$lat$vals
# resx <- xs[2] - xs[1]
# resy <- ys[2] - ys[1]
# max_dist <- sqrt((resx/2)^2 + (resy/2)^2)
# xy_points <- expand.grid(xs, ys)
# xy_extract <- closest_point(points = xy_points, 
#                             target = country_metadata %>% select(longitude, latitude))
# xy_extract$station <- country_metadata$station
# xy_extract$req_longitude <- country_metadata$longitude
# xy_extract$req_latitude <- country_metadata$latitude
# xy_extract$dist <- apply(xy_extract, 1, function(r) {
#   sp::spDistsN1(matrix(as.numeric(c(r[["Var1"]], r[["Var2"]])), ncol = 2),
#                 as.numeric(c(r[["req_longitude"]], r[["req_latitude"]])))
# }
# )
# stopifnot(all(xy_extract$dist <= max_dist))
# print(nc$dim$time$units)
# nc_close(nc)
# 
# tamsat_dfs <- list()
# pb <- txtProgressBar(min = 0, max = length(files) * nrow(xy_extract), style = 3)
# count <- 0
# for(f in files) {
#   print(f)
#   nc <- nc_open(f)
#   df <- tidync(f) 
#   for(i in seq_len(nrow(xy_extract))) {
#     df_tmp <- df %>%
#       hyper_filter(lon = lon == xy_extract[i, 1],
#                    lat = lat == xy_extract[i, 2]) %>%
#       hyper_tibble() %>%
#       mutate(date = as.Date(time, origin = as.Date(substr(nc$dim$time$units, 12, 21))))
#     df_tmp$station <- xy_extract$station[i]
#     df_tmp$req_longitude <- xy_extract$req_longitude[i]
#     df_tmp$req_latitude <- xy_extract$req_latitude[i]
#     df_tmp$dist <- xy_extract$dist[i]
#     tamsat_dfs[[length(tamsat_dfs) + 1]] <- df_tmp
#     count <- count + 1
#     setTxtProgressBar(pb, count)
#   }
#   nc_close(nc)
# }
# zambia_tamsat <- bind_rows(tamsat_dfs)
# 
# zambia_tamsat <- zambia_tamsat %>% select(station, date, tamsat_rain = rfe)
# 
# saveRDS(zambia_tamsat, here("data", "station", "cleaned", paste0(country, "_tamsat.RDS")))
# 
# zambia <- left_join(zambia, zambia_tamsat, by = c("station", "date"))
# 
# saveRDS(zambia, here("data", "station", "cleaned", paste0(country, "_gridded.RDS"))


# Save all ----------------------------------------------------------------

saveRDS(zambia, here("data", "station", "cleaned", paste0(country, "_gridded.RDS")))
