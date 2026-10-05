# Map regional birth changes and plot projected regional birth time series.
#
# Sum maternal ages within each path, compare with observed jump-off births,
# then map the 5th percentile, median, and 95th percentile on a shared scale.
# Use Statistics Finland's 2026 regional boundaries, matching the birth data.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(ggplot2)
library(sf)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(
  births = "./out/population-projection-births-maternal_age_region.csv",
  observed = "./dat/fertility/fertility-download-births-year_region.csv",
  regions = "./dat/population/finnish_regions_2026.geojson",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  map = "./out/population-projection-births_relative_change-region.svg",
  timeseries = "./out/population-projection-births-region.svg",
  absolute_change = "./out/population-projection-births_absolute_change-region.svg"
)
config <- read_yaml(paths$input$config.yaml)
source(paths$input$global_objects.R)
cnst <- within(list(), {
  jumpoff <- config$forecast$jumpoff
  target <- config$forecast$target
  nsim <- config$simulations$nsim
  maternal_ages <- 15:49
  years <- seq.int(jumpoff + 1, target)
  probs <- c(0.05, 0.5, 0.95)
  panels <- c("5th percentile", "Median", "95th percentile")
  colors <- config$figspec$colors$relative_change
  source <- "Source: Statistics Finland, tables 11rd, 12ds, 12ag, 11a7 and 12dy; our stochastic projections."
  boundary_url <- paste0(
    "https://geo.stat.fi/geoserver/tilastointialueet/wfs?",
    "service=WFS&version=2.0.0&request=GetFeature&",
    "typeName=tilastointialueet:maakunta1000k_2026&outputFormat=json"
  )
})

# Prepare regional birth changes ------------------------------------------

observed <- read_csv(paths$input$observed, show_col_types = FALSE) |>
  filter(year == cnst$jumpoff) |>
  select(region, baseline = births)
stopifnot(
  nrow(observed) > 0,
  !anyNA(observed),
  !anyDuplicated(observed$region),
  all(is.finite(observed$baseline)),
  all(observed$baseline > 0)
)

# Aggregate each chunk, then combine partial totals across chunk boundaries.
# This retains all years without materialising the full maternal-age table.
births <- read_csv_chunked(
  paths$input$births,
  callback = DataFrameCallback$new(function(data, pos) {
    stopifnot(
      !anyNA(data),
      all(is.finite(data$births)),
      all(data$births >= 0),
      all(data$maternal_age %in% cnst$maternal_ages),
      !anyDuplicated(data[c("year", "sim", "region", "maternal_age")])
    )
    data |>
      group_by(year, region, sim) |>
      summarise(births = sum(births), n_age = n(), .groups = "drop")
  }),
  chunk_size = 100000,
  col_types = cols_only(
    year = col_integer(), sim = col_integer(), maternal_age = col_integer(),
    region = col_character(), births = col_double()
  ),
  progress = FALSE
) |>
  group_by(year, region, sim) |>
  summarise(births = sum(births), n_age = sum(n_age), .groups = "drop")
stopifnot(
  !anyNA(births),
  all(is.finite(births$births)),
  all(births$births >= 0),
  all(births$n_age == length(cnst$maternal_ages)),
  setequal(births$year, cnst$years),
  setequal(births$region, observed$region),
  setequal(births$sim, seq_len(cnst$nsim)),
  nrow(births) == nrow(observed) * cnst$nsim * length(cnst$years)
)
birth_intervals <- births |>
  group_by(year, region) |>
  SummariseForecast("births", config$figspec$forecast$probs) |>
  bind_rows(observed |>
    transmute(year = cnst$jumpoff, region,
              lower = baseline, median = baseline, upper = baseline))

changes <- births |>
  filter(year == cnst$target) |>
  left_join(observed, by = "region", relationship = "many-to-one") |>
  mutate(change = births / baseline - 1)
predictions <- changes |>
  group_by(region) |>
  reframe(
    prediction = factor(cnst$panels, levels = cnst$panels),
    change = quantile(change, cnst$probs, names = FALSE)
  )

# Acquire and join regional boundaries ------------------------------------

# Cache acquired geography in dat/, not in the persistent output directory.
if (!file.exists(paths$input$regions)) {
  download.file(cnst$boundary_url, paths$input$regions, mode = "wb")
}
regions <- st_read(paths$input$regions, quiet = TRUE) |>
  st_transform(3067) |>
  mutate(region = paste0("MK", maakunta)) |>
  select(region, region_name = name)
stopifnot(
  !anyDuplicated(regions$region),
  setequal(regions$region, predictions$region),
  !any(st_is_empty(regions))
)
map_data <- regions |>
  left_join(predictions, by = "region", relationship = "one-to-many")

# Plot --------------------------------------------------------------------

# A symmetric scale centers zero and is identical across all three panels.
limit <- max(abs(predictions$change))
if (limit == 0) limit <- 0.01
map <- ggplot(map_data) +
  geom_sf(aes(fill = change), color = "white", linewidth = 0.15) +
  facet_wrap(~prediction, nrow = 1) +
  scale_fill_gradient2(
    low = cnst$colors$decrease,
    mid = cnst$colors$zero,
    high = cnst$colors$increase,
    midpoint = 0,
    limits = c(-limit, limit),
    labels = scales::label_percent(accuracy = 1),
    name = "Change in births"
  ) +
  coord_sf(datum = NA) +
  labs(
    caption = paste(
      cnst$source,
      sprintf("Births in %d relative to observed %d births; percentiles across paths.",
              cnst$target, cnst$jumpoff),
      "Boundaries: Statistics Finland, 2026 (1:1,000,000). Includes Åland.",
      sep = "\n"
    )
  ) +
  theme_void(base_size = 8) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold")
  )

# Plot regional birth time series -----------------------------------------

regional_births <- birth_intervals |>
  left_join(st_drop_geometry(regions), by = "region",
            relationship = "many-to-one")
birth_paths <- births |>
  filter(sim <= config$figspec$forecast$npaths) |>
  select(year, region, sim, births) |>
  bind_rows(bind_rows(lapply(seq_len(config$figspec$forecast$npaths), function(sim) {
    observed |> transmute(year = cnst$jumpoff, region, sim = sim, births = baseline)
  }))) |>
  left_join(st_drop_geometry(regions), by = "region", relationship = "many-to-one")

PlotRegionalBirths <- function(data, draws) {
  ggplot(data, aes(year, median)) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              fill = config$figspec$colors$forecast$pi) +
  geom_line(data = draws, aes(y = births, group = sim),
            color = config$figspec$colors$forecast$median, alpha = 0.3, linewidth = 0.2) +
  geom_line(color = config$figspec$colors$forecast$median, linewidth = 0.5) +
  geom_point(data = function(data) filter(data, year == cnst$jumpoff), size = 0.6) +
  facet_wrap(~region_name, ncol = 4, scales = "free_y") +
  scale_x_continuous(breaks = c(cnst$jumpoff, 2035, cnst$target)) +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  labs(
    x = "Year", y = "Births",
    caption = paste(
      cnst$source,
      ForecastLabel(config), "Separate y-scales.",
      sprintf("Points: observed %d births. Forecast totals sum all maternal ages.", cnst$jumpoff),
      sep = "\n"
    )
  ) +
  MyGGplotTheme() +
  theme(strip.text = element_text(size = 7))
}
timeseries <- PlotRegionalBirths(regional_births, birth_paths)

# Plot absolute changes from observed jump-off births ---------------------

# Subtracting a fixed baseline shifts every quantile by the same amount.
absolute_changes <- regional_births |>
  left_join(observed, by = "region", relationship = "many-to-one") |>
  mutate(across(c(lower, median, upper), ~ .x - baseline))
absolute_paths <- birth_paths |>
  left_join(observed, by = "region", relationship = "many-to-one") |>
  mutate(births = births - baseline)
absolute_change <- PlotRegionalBirths(absolute_changes, absolute_paths) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50",
             linewidth = 0.3) +
  labs(
    y = sprintf("Births minus %d births", cnst$jumpoff),
    caption = paste(
      cnst$source,
      ForecastLabel(config), "Separate y-scales.",
      sprintf("Zero denotes no change from observed %d births.", cnst$jumpoff),
      sep = "\n"
    )
  )

# Export ------------------------------------------------------------------

ExportSVG(map, paths$output$map,
          width = config$figspec$dimensions$width, height = 125)
ExportSVG(timeseries, paths$output$timeseries,
          width = config$figspec$dimensions$width, height = 200)
ExportSVG(absolute_change, paths$output$absolute_change,
          width = config$figspec$dimensions$width, height = 200)
