library(tidyverse)
library(here)

# COMBINING KENYA DATA ------------------------------------------------------------------------
kenya_stations <- readxl::read_excel(here("data", "station", "gauge", "kenya_station.xlsx"))
names(kenya_stations) <- c("station", "date", "rain")
kenya_stations <- kenya_stations %>%
  dplyr::mutate(year = lubridate::year(date),
                month = lubridate::month(date),
                day = lubridate::day(date)) %>%
  dplyr::select(c(station, date, year, month, day, rain))

kenya_stations <- kenya_stations %>%
  filter(year >= 2000) %>%
  filter(year <= 2021)

df1 <- readRDS(here("data", "station", "cleaned", paste0("kenya", "_gcmp.RDS")))
df2 <- readRDS(here("data", "station", "cleaned", paste0("kenya", "_imerg.RDS")))
df3 <- readRDS(here("data", "station", "cleaned", paste0("kenya", "_chirps.RDS")))
df4 <- readRDS(here("data", "station", "cleaned", paste0("kenya", "_rfe2.RDS")))
df5 <- readRDS(here("data", "station", "cleaned", paste0("kenya", "_tamsat.RDS")))

df3 <- df3 %>% dplyr::mutate(date = as.Date(date))
df4 <- df4 %>% dplyr::mutate(date = as.Date(date))
df5 <- df5 %>% dplyr::mutate(date = as.Date(date))

kenya_stations <- full_join(kenya_stations, df1)
kenya_stations <- full_join(kenya_stations, df2)
kenya_stations <- full_join(kenya_stations, df3)
kenya_stations <- full_join(kenya_stations, df4)
kenya_stations <- full_join(kenya_stations, df5)

kenya_stations <- kenya_stations %>%
  filter(year >= 2000) %>%
  filter(year <= 2021)

kenya_stations <- kenya_stations %>%
  mutate(chirps_rain = as.numeric(chirps_rain),
         rfe2_rain = as.numeric(rfe2_rain),
         tamsat_rain = as.numeric(tamsat_rain))

writexl::write_xlsx(kenya_stations, here("data", "station", "cleaned", "kenya_stations.xlsx"))

# 
# unique(kenya_stations$station)
# unique(x)
# COMBINING ZAMBIA DATA ------------------------------------------------------------------------
zambia_stations <- readxl::read_excel(here("data", "station", "gauge", "zambia_station.xlsx"))
names(zambia_stations) <- c("station", "date", "s_year", "s_month", "s_doy", "rain", "month", "year")
zambia_stations <- zambia_stations %>%
  dplyr::select(c(station, date, year, month, rain))

zambia_stations <- zambia_stations %>%
  filter(year >= 2000) %>%
  filter(year <= 2021)

zambia_stations <- zambia_stations %>%
  dplyr::mutate(station = stringr::str_to_title(station)) # MANSA MET in capitals for the others still

df1 <- readRDS(here("data", "station", "cleaned", paste0("zambia", "_gcmp.RDS")))
df2 <- readRDS(here("data", "station", "cleaned", paste0("zambia", "_imerg.RDS")))
df3 <- readRDS(here("data", "station", "cleaned", paste0("zambia", "_chirps.RDS")))
df4 <- readRDS(here("data", "station", "cleaned", paste0("zambia", "_rfe2.RDS")))
df5 <- readRDS(here("data", "station", "cleaned", paste0("zambia", "_tamsat.RDS")))

df3 <- df3 %>% dplyr::mutate(date = as.Date(date))
df4 <- df4 %>% dplyr::mutate(date = as.Date(date))
df5 <- df5 %>% dplyr::mutate(date = as.Date(date))

zambia_stations <- full_join(zambia_stations, df1)
zambia_stations <- full_join(zambia_stations, df2)
zambia_stations <- full_join(zambia_stations, df3)
zambia_stations <- full_join(zambia_stations, df4)
zambia_stations <- full_join(zambia_stations, df5)

zambia_stations <- zambia_stations %>%
  filter(year >= 2000) %>%
  filter(year <= 2021)

zambia_stations <- zambia_stations %>%
  mutate(chirps_rain = as.numeric(chirps_rain),
         rfe2_rain = as.numeric(rfe2_rain),
         tamsat_rain = as.numeric(tamsat_rain))

writexl::write_xlsx(zambia_stations, here("data", "station", "cleaned", "zambia_stations.xlsx"))





