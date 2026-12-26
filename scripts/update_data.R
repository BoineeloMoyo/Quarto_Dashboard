# Refresh the dashboard's data. Run from the project folder:
#   Rscript scripts/update_data.R
#
# Weather:   NASA POWER, daily values at one point per district, 2010 to now
# Emissions: Our World in Data CO2 and GHG dataset, 2010 to latest year
#
# Writes data/climate_monthly.csv and data/ghg_emissions.csv.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(jsonlite)
})

start_year <- 2010

# Main town (or centre, for large districts) used to represent each district
districts <- tribble(
  ~district,        ~lat,    ~lon,
  "Chobe",          -17.82,  25.15,
  "North-West",     -19.98,  23.42,
  "North-East",     -21.00,  27.40,
  "Francistown",    -21.17,  27.51,
  "Central",        -22.39,  26.71,
  "Selibe-Phikwe",  -21.98,  27.84,
  "Ghanzi",         -21.70,  21.65,
  "Kweneng",        -24.40,  25.50,
  "Kgatleng",       -24.42,  26.15,
  "Jwaneng",        -24.60,  24.73,
  "Gaborone",       -24.65,  25.91,
  "Kgalagadi",      -24.93,  21.83,
  "Southern",       -24.97,  25.34,
  "South-East",     -24.87,  25.87,
  "Lobatse",        -25.22,  25.68
)

fetch_power <- function(district, lat, lon) {
  url <- paste0(
    "https://power.larc.nasa.gov/api/temporal/daily/point",
    "?parameters=T2M,T2M_MAX,PRECTOTCORR,QV2M,PS&community=AG&format=JSON",
    "&latitude=", lat, "&longitude=", lon,
    "&start=", start_year, "0101&end=", format(Sys.Date() - 1, "%Y%m%d")
  )
  for (attempt in 1:3) {
    res <- try(fromJSON(url)$properties$parameter, silent = TRUE)
    if (!inherits(res, "try-error")) break
    Sys.sleep(5 * attempt)
  }
  if (inherits(res, "try-error")) stop("NASA POWER request failed for ", district)
  as_tibble(lapply(res, function(x) na_if(as.numeric(unlist(x)), -999))) |>
    mutate(district = district, date = as.Date(names(res$T2M), "%Y%m%d"))
}

daily <- bind_rows(parallel::mclapply(
  seq_len(nrow(districts)),
  function(i) do.call(fetch_power, as.list(districts[i, ])),
  mc.cores = 4
))
stopifnot(n_distinct(daily$district) == nrow(districts))

climate <- daily |>
  mutate(
    year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m")),
    # Absolute humidity (g/m3) = specific humidity (g/kg) x air density (kg/m3)
    abs_humidity = QV2M * PS * 1000 / (287.05 * (T2M + 273.15) * (1 + 0.608 * QV2M / 1000)),
    days_in_month = as.integer(format(as.Date(format(date, "%Y-%m-01")) + 31, "%d")),
    days_in_month = 32L - days_in_month
  ) |>
  drop_na(T2M, T2M_MAX, PRECTOTCORR, abs_humidity) |>
  group_by(district, year, month) |>
  # Only complete months, so a half-finished month never looks cool or dry
  filter(n() == first(days_in_month)) |>
  summarise(
    avg_max_temp_c = round(mean(T2M_MAX), 2),
    avg_temp_c = round(mean(T2M), 2),
    rainfall_mm = round(sum(PRECTOTCORR), 1),
    abs_humidity_g_m3 = round(mean(abs_humidity), 2),
    .groups = "drop"
  )

ghg <- read_csv(
  "https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv",
  show_col_types = FALSE
) |>
  filter(country == "Botswana", year >= start_year) |>
  select(year, co2_mt = co2, methane_mt_co2e = methane, nitrous_oxide_mt_co2e = nitrous_oxide,
         co2_per_person_t = co2_per_capita) |>
  drop_na()

write_csv(climate, "data/climate_monthly.csv")
write_csv(ghg, "data/ghg_emissions.csv")
message("Weather to ", max(climate$year * 100 + climate$month), ", emissions to ", max(ghg$year))
