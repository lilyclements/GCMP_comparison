library(verification)

country <- "zambia"

# Let's do Zambia
if (country == "zambia"){
  rain_season <- c(11, 12, 1, 2, 3)
}

# Reading in our data
station_data <- readxl::read_excel(here("data", "station", "cleaned", paste0(country, "_stations.xlsx")))

colour_scale_values <- 
  c("chirps_rain" = "#FDE729",
    "era5_rain" = "#76D04C",
    "gcmp_rain" = "#4F0F5E",
    "imerg_rain" = "#4F90A2",
    "rfe2_rain" = "#999999",
    "rain" = "red",
    "tamsat_rain" = "#FEA21A")

## Comparing your station data vs your products data

# 1. Occurrence metrics: POD, FAR, HSS, Number of rain days
# 2. Intensity metrics: Mean rainfall, Maximum rainfall, High rainfall days (>20 mm)
# 3. Seasonal behaviour: 5-day rainfall accumulation, Dry spell length
# 4. Statistical metrics: RMSE, Bias, Correlation

# stack the data
# TODO: getting era5_rain
rain_stack <- station_data %>%
  mutate(rain = as.numeric(rain)) %>%
  pivot_longer(cols = c("rain", "chirps_rain", "tamsat_rain", "gcmp_rain", "imerg_rain", "rfe2_rain"),
               names_to = "source",
               values_to = "rr")
rain_stack <- rain_stack %>%
  dplyr::mutate(source = as.factor(source)) %>%
  dplyr::mutate(source = forcats::fct_relevel(source,
                                              c("chirps_rain","era5_rain", "imerg_rain",
                                                "rfe2_rain",
                                                "tamsat_rain", "gcmp_rain", "rain")))

# Create Rain Day Variable
rain_stack <- rain_stack %>%
  mutate(rainday = rr > 0.85)

# METRIC 1: Low Rainfall Metric
low_rain <- rain_stack %>%
  filter(month %in% rain_season) %>%
  filter(rr < 2) %>%
  group_by(station, source, year) %>%
  summarise(n_low = n(), .groups = "drop")

low_rain_wide <- low_rain %>%
  pivot_wider(names_from = source, values_from = n_low)

# note that this will be run with other data frames too later.
low_rain_metrics <- low_rain_wide %>%
  mutate(chirps_diff = chirps_rain - rain,
         imerg_diff = imerg_rain - rain,
         rfe2_diff = rfe2_rain - rain,
         tamsat_diff = tamsat_rain - rain,
         gcmp_diff = gcmp_rain - rain) %>%
  dplyr::select(c(station, year, rain, ends_with("_diff")))
  
         # gcmp_cor = cor(gcmp_rain, rain, use="complete.obs"),
         # imerg_cor = cor(imerg_rain, rain, use="complete.obs"))
# plot
ggplot(low_rain,
       aes(x = year, y = n_low, colour = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Number of days <2mm",
    x = "Year",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)


# METRIC 2: FIVE DAY RAINFALL ACCUMULATION
# rainfall over five days
rain_stack <- rain_stack %>%
  arrange(station, source, date) %>%
  group_by(station, source) %>%
  mutate(rain5 = zoo::rollsum(rr, 5, fill = NA, align = "right"))

# then compare max_seasonal_rain for the 5 days
# looking at rainy season (Jan, Feb, Mar, Nov, Dec)
rain5_metrics <- rain_stack %>%
  filter(month %in% rain_season) %>%
  group_by(station, source, year) %>%
  summarise(max_rain5 = max(rain5, na.rm=TRUE)) 

rain5_metrics_wider <- rain5_metrics %>%
  pivot_wider(names_from = source, values_from = max_rain5)

# plot
ggplot(rain5_metrics,
       aes(x = year, y = max_rain5, colour = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Maximum Seasonal Rain over 5 Days",
    x = "Year",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)


# METRIC 3: HIGH RAINFALL (ABOVE A THRESHOLD: 20mm)
# looking at rainy season (Jan, Feb, Mar, Nov, Dec)
threshold <- 20
high_rain <- rain_stack %>%
  filter(month %in% rain_season) %>%
  filter(rr > 20) %>%
  group_by(station, source, year) %>%
  summarise(n_high = n())

high_rain_wider <- high_rain %>%
  pivot_wider(names_from = source, values_from = n_high)

ggplot(high_rain,
       aes(x = year, y = n_high, colour = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Number of rainy days above 20mm",
    x = "Year",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)

# METRIC 4: NUMBER OF RAINY DAYS A MONTH
# define rain day
rain_stack <- rain_stack %>%
  dplyr::mutate(rainday = ifelse(rr >= 0.85, 1, 0))

monthly_rain_days <- rain_stack %>%
  #filter(month %in% rain_season) %>%
  group_by(station, source, year, month) %>%
  summarise(n_rain = sum(rainday, na.rm=TRUE))

ggplot(monthly_rain_days,
       aes(month, n_rain, colour=source)) +
  stat_summary(fun=mean, geom="line", linewidth = 1) +
  facet_wrap(~station) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values) +
  scale_x_continuous(breaks = c(1, 3, 5, 7, 9, 11)) +
  labs(y = "Average Number of Rainy Days")

### Question: Do we want to look at rainy days a year?
### John suggests that we check this as there's good reasons why not. 
# METRIC 4.5: NUMBER OF RAINY DAYS A YEAR
annual_rain_days <- rain_stack %>%
  filter(month %in% rain_season) %>%
  group_by(station, source, year) %>%
  summarise(n_rain = sum(rainday, na.rm=TRUE))

ggplot(annual_rain_days,
       aes(x = year, y = n_rain, colour = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Number of rainy days each year (in the rainy season)",
    x = "Year",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)

# TODO: SET UP FOR ALL SOURCE TYPES ############################################
################################################################################
################################################################################
# METRIC 5: POD, FAR, HSS (TODO: Need to check how I'm doing this)
# Join gauge and product:
# Rainfall occurrence detection -------------------------------------------
occurrence_source <- c("chirps_rain", "imerg_rain", "rfe2_rain", "tamsat_rain", "gcmp_rain") # era5_rain

rain_stack_occ <- rain_stack %>%
  ungroup() %>%
  filter(source == "rain") %>%
  rename(rr_station = rr,
         rainday_station = rainday) %>%
  dplyr::select(station, date, rainday_station, rr_station)

rain_comp_occ <- rain_stack %>%
  filter(source != "rain" & source %in% occurrence_source) %>%
  left_join(rain_stack_occ, by = c("station", "date"))

rain_pod_hss_occ <- rain_comp_occ %>%
  group_by(station, source) %>%
  summarise(ver = list(verify(rainday_station, rainday, frcst.type = "binary",
                              obs.type = "binary")),
            POD = map_dbl(ver, ~ .x$POD),
            FAR = map_dbl(ver, ~ .x$FAR),
            HSS = map_dbl(ver, ~ .x$HSS)) %>%
  dplyr::select(-ver) %>%
  pivot_longer(cols = c(POD, FAR, HSS), names_to = "metric", values_to = "value",
               names_ptypes = factor(levels = c("POD", "FAR", "HSS")))

ggplot(rain_pod_hss_occ,
       aes(x = metric, y = value, fill = source)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  facet_wrap(vars(station), axes = "all_x") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    x = "Metric",
    y = "Metric value",
    fill = "Source"
  ) +
  theme_bw() +
  scale_fill_manual(values = colour_scale_values)

# METRIC 6: Dry Spell Index
# Number of days of rain in n days
# OK, so now I need some R code to do this dry spell index. 
# the number of rainy days within a period of time, where we only lok at the rainy days that exceed 5 consecutive rainy days

dry_spell_year <- rain_stack %>%
  filter(month %in% rain_season) %>%
  arrange(station, date) %>%
  group_by(station, year, source) %>%
  summarise(
    dry_index = dry_spell_index(rainday, min_length = 5)
  )

ggplot(dry_spell_year,
       aes(x = year, y = dry_index, colour = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Dry Spells",
    x = "Year",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)


dry_spell_month <- rain_stack %>%
  filter(month %in% rain_season) %>%
  arrange(station, date) %>%
  group_by(station, month, source) %>%
  summarise(
    dry_index = dry_spell_index(rainday, min_length = 5)
  )
dry_spell_month <- dry_spell_month %>%
  mutate(month = factor(month, levels = c(10, 11, 12, 1, 2, 3)))
ggplot(dry_spell_month,
       aes(x = month, y = dry_index, colour = source, group = source)) +
  geom_line(linewidth = 1) +
  facet_wrap(~station) +
  labs(
    y = "Dry Spells",
    x = "Month",
    colour = "Source"
  ) +
  theme_bw() +
  scale_color_manual(values = colour_scale_values)




# METRICS 6: Other useful ones
# RMSE: sqrt(mean((GCMP - Gauge)^2))
# Bias: mean(GCMP - Gauge)
# Correlation: cor(GCMP, Gauge)


# METRIC TODO: SPELHSS# METRIC TODO: SPELLS DRY ON EMILYS DEFINITION
# Dry spell metric – one that Emily has been using / taken to (written on ipad)


# Comparing in plot
rain_compare_amt <- rain_stack %>%
  pivot_wider(names_from = source, values_from = rr)

ggplot(rain_compare_amt,
       aes(Gauge, GCMP)) +
  geom_point(alpha=0.3) +
  geom_abline(slope=1, intercept=0) +
  facet_wrap(~Station)
