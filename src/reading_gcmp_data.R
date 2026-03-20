# Setting up for the country -----------------------------------------------------
country <- "kenya"
country_metadata <- readxl::read_excel(here("data", "station", "processed",
                                            paste0(country, "_metadata.xlsx")))

# Reading in the data -----------------------------------------------------
df <- gmcp_extract_points(
  data_dir = "D:/GCMP",
  year_from = 2000,
  year_to   = 2021,
  lon = country_metadata$Lon,
  lat = country_metadata$Lat,
  station_names = country_metadata$Station
)


# Checking and saving the data -------------------------------------------------
head(df)

names(df) <- c("station", "date", "gcmp_rain")

head(df)

unique(df$station)

saveRDS(df, here("data", "station", "cleaned", paste0(country, "_gcmp.RDS")))



# Combining Different Data Types -----------------------------------------------
# ## GHANA '''''''
# ghana_stations <- readxl::read_excel(here("data", "station", "cleaned", "ghana_stations.xlsx"))
# ghana_stations <- ghana_stations %>%
#   filter(year >= 2000) %>%
#   filter(year <= 2021)
# 
# #df <- readRDS(here("data", "station", "cleaned", paste0("ghana", "_gcmp.RDS")))
# df <- readRDS(here("data", "station", "cleaned", paste0("ghana", "_imerg.RDS")))
# 
# ghana_stations <- full_join(ghana_stations, df)
# 
# ghana_stations$era5_rain <- as.numeric(ghana_stations$era5_rain)
# ghana_stations$era5_rain <- round(ghana_stations$era5_rain, 5)
# 
# writexl::write_xlsx(ghana_stations, here("data", "station", "cleaned", "ghana_stations.xlsx"))


