# Refresh the dashboard's data. Run from the project folder:
#   Rscript scripts/update_data.R
#
# Weather:   NASA POWER, daily values at one point per district
# Sunshine:  Open-Meteo historical weather, last full year
# Emissions: Our World in Data (gases, and Climate Watch sectors)
#
# Writes climate_monthly, climate_normals, sunshine, ghg_emissions and
# ghg_sectors as CSV files in data/.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(jsonlite)
})

start_year <- 2010          # first year shown on the dashboard
normal_years <- 1991:2020   # standard 30-year baseline for "normal"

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

# Download several files at once, a few at a time, retrying any that fail
download_all <- function(urls, batch = 5) {
  files <- tempfile(rep("dl", length(urls)))
  for (attempt in 1:3) {
    todo <- which(!file.exists(files) | file.size(files) %in% c(0, NA))
    if (length(todo) == 0) return(files)
    if (attempt > 1) Sys.sleep(10)
    for (i in split(todo, ceiling(seq_along(todo) / batch))) {
      try(suppressWarnings(download.file(urls[i], files[i], method = "libcurl", quiet = TRUE)), silent = TRUE)
    }
  }
  if (any(!file.exists(files))) stop("Download failed: ", urls[!file.exists(files)][1])
  files
}
options(timeout = 120)

# ---- Weather ----------------------------------------------------------------
power_files <- download_all(paste0(
  "https://power.larc.nasa.gov/api/temporal/daily/point",
  "?parameters=T2M,T2M_MAX,PRECTOTCORR,QV2M,PS&community=AG&format=JSON",
  "&latitude=", districts$lat, "&longitude=", districts$lon,
  "&start=", min(normal_years), "0101&end=", format(Sys.Date() - 1, "%Y%m%d")
))
read_power <- function(file, district) {
  res <- fromJSON(file)$properties$parameter
  as_tibble(lapply(res, function(x) na_if(as.numeric(unlist(x)), -999))) |>
    mutate(district = district, date = as.Date(names(res$T2M), "%Y%m%d"))
}
daily <- bind_rows(Map(read_power, power_files, districts$district))
stopifnot(n_distinct(daily$district) == nrow(districts))

all_months <- daily |>
  mutate(
    year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m")),
    # Absolute humidity (g/m3) = specific humidity (g/kg) x air density (kg/m3)
    abs_humidity = QV2M * PS * 1000 / (287.05 * (T2M + 273.15) * (1 + 0.608 * QV2M / 1000)),
    days_in_month = 32L - as.integer(format(as.Date(format(date, "%Y-%m-01")) + 31, "%d"))
  ) |>
  drop_na(T2M, T2M_MAX, PRECTOTCORR, abs_humidity) |>
  group_by(district, year, month) |>
  # Only complete months, so a half-finished month never looks cool or dry
  filter(n() == first(days_in_month)) |>
  summarise(
    avg_max_temp_c = mean(T2M_MAX), avg_temp_c = mean(T2M),
    rainfall_mm = sum(PRECTOTCORR), abs_humidity_g_m3 = mean(abs_humidity),
    .groups = "drop"
  )

normals <- all_months |>
  filter(year %in% normal_years) |>
  group_by(district, month) |>
  summarise(across(avg_max_temp_c:abs_humidity_g_m3, ~ round(mean(.x), 2)), .groups = "drop")

climate <- all_months |>
  filter(year >= start_year) |>
  mutate(across(avg_max_temp_c:abs_humidity_g_m3, ~ round(.x, 2)))

# ---- Sunshine ---------------------------------------------------------------
sun_year <- as.integer(format(Sys.Date(), "%Y")) - 1L
sun_file <- download_all(paste0(
  "https://archive-api.open-meteo.com/v1/archive?daily=sunshine_duration",
  "&timezone=Africa%2FGaborone&latitude=", paste(districts$lat, collapse = ","),
  "&longitude=", paste(districts$lon, collapse = ","),
  "&start_date=", sun_year, "-01-01&end_date=", sun_year, "-12-31"
))
sun <- fromJSON(sun_file, simplifyVector = FALSE)
sunshine <- tibble(
  district = districts$district, year = sun_year,
  sunshine_hours = vapply(sun, function(x) round(sum(unlist(x$daily$sunshine_duration)) / 3600), 0)
)

# ---- Emissions --------------------------------------------------------------
owid_files <- download_all(c(
  "https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv",
  "https://ourworldindata.org/grapher/ghg-emissions-by-sector.csv?v=1&csvType=filtered&country=~BWA&useColumnShortNames=true"
))
owid <- read_csv(owid_files[1], show_col_types = FALSE) |>
  filter(country %in% c("Botswana", "World"), year >= start_year)
world <- owid |> filter(country == "World") |> select(year, world_ghg = total_ghg)
ghg <- owid |>
  filter(country == "Botswana") |>
  left_join(world, by = "year") |>
  transmute(
    year,
    # CO2 includes land use: it is the total minus the other two gases
    co2_mt = round(total_ghg - methane - nitrous_oxide, 2),
    methane_mt_co2e = round(methane, 2), nitrous_oxide_mt_co2e = round(nitrous_oxide, 2),
    total_mt_co2e = round(total_ghg, 2), per_person_t_co2e = round(ghg_per_capita, 2),
    share_of_world_pct = round(100 * total_ghg / world_ghg, 3)
  ) |>
  drop_na()

sectors <- read_csv(owid_files[2], show_col_types = FALSE) |>
  filter(year >= start_year) |>
  select(year, ends_with("_ghg_emissions")) |>
  rename_with(~ sub("_ghg_emissions$", "", .x)) |>
  mutate(across(-year, ~ round(.x / 1e6, 2)))

write_csv(climate, "data/climate_monthly.csv")
write_csv(normals, "data/climate_normals.csv")
write_csv(sunshine, "data/sunshine.csv")
write_csv(ghg, "data/ghg_emissions.csv")
write_csv(sectors, "data/ghg_sectors.csv")
message("Weather to ", max(climate$year * 100 + climate$month), ", gases to ", max(ghg$year),
        ", sectors to ", max(sectors$year))
