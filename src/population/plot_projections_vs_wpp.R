# Benchmark Finland's national projections against WPP 2024 medium.
#
# Sum within each simulation before computing medians and 80% intervals.
# Show ten complete paths alongside each summary.
# Align end-year stocks with WPP's following January and convert thousands to
# persons/events. Compare levels and changes from each source's own baseline.
# WPP agreement is a model comparison, not a test of predictive accuracy.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(ggplot2)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(
  population = "./out/population-projection-population-age_sex.csv",
  births = "./out/fertility-projection-births-maternal_age.csv",
  deaths = "./out/mortality-projection-deaths-age_sex.csv",
  netmigration = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  observed_population = "./dat/population/finnish_population_by_age_year_sex.csv",
  observed_births = "./dat/fertility/fertility-download-births-year_region.csv",
  observed_deaths = "./dat/mortality/finnish_deaths_by_age_sex_year.csv",
  observed_netmigration = "./dat/migration/finnish_netmigration_by_age_year_sex.csv",
  wpp = "./dat/population/wpp2024_demographic_indicators_medium_finland.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  levels = "./out/population-diagnostic-wpp_levels-component.svg",
  changes = "./out/population-diagnostic-wpp_absolute_change-component.svg",
  comparison = "./out/population-diagnostic-wpp_comparison-component.csv"
)
config <- read_yaml(paths$input$config.yaml)
source(paths$input$global_objects.R)
cnst <- within(list(), {
  jumpoff <- config$forecast$jumpoff
  target <- config$forecast$target
  years <- seq.int(jumpoff, target)
  nsim <- config$simulations$nsim
  measures <- c("population", "births", "deaths", "netmigration")
  labels <- c("Population (31 December)", "Annual births", "Annual deaths",
              "Annual net migration")
  nseries <- c(population = 202, births = 35, deaths = 202, netmigration = 32)
  colors <- config$figspec$colors$benchmark
})

# Aggregate and summarise our national paths -------------------------------

ReadNational <- function(path, measure, nseries) {
  types <- list(year = col_integer(), h = col_integer(), sim = col_integer())
  types[[measure]] <- col_double()
  totals <- read_csv_chunked(
    path,
    callback = DataFrameCallback$new(function(data, pos) {
      names(data)[names(data) == measure] <- "value"
      stopifnot(
        !anyNA(data),
        all(is.finite(data$value)),
        all(data$year == cnst$jumpoff + data$h)
      )
      if (measure != "netmigration") stopifnot(all(data$value >= 0))
      data |>
        group_by(year, sim) |>
        summarise(value = sum(value), nseries = n(), .groups = "drop")
    }),
    chunk_size = 100000,
    col_types = do.call(cols_only, types),
    progress = FALSE
  ) |>
    group_by(year, sim) |>
    summarise(value = sum(value), nseries = sum(nseries), .groups = "drop")
  stopifnot(
    all(is.finite(totals$value)),
    all(totals$nseries == nseries),
    setequal(totals$year, cnst$years[-1]),
    setequal(totals$sim, seq_len(cnst$nsim)),
    nrow(totals) == (length(cnst$years) - 1) * cnst$nsim
  )
  list(
    summary = totals |>
      group_by(year) |>
      SummariseForecast("value", config$figspec$forecast$probs) |>
      mutate(measure = measure),
    paths = totals |>
      filter(sim <= config$figspec$forecast$npaths) |>
      select(year, sim, value) |>
      mutate(measure = measure)
  )
}

baselines <- bind_rows(lapply(cnst$measures, function(measure) {
  data <- read_csv(paths$input[[paste0("observed_", measure)]],
                   show_col_types = FALSE) |>
    filter(year == cnst$jumpoff)
  stopifnot(nrow(data) > 0, all(is.finite(data[[measure]])))
  tibble(measure = measure, our_baseline = sum(data[[measure]]))
}))
our_results <- lapply(cnst$measures, function(measure) {
  ReadNational(paths$input[[measure]], measure, cnst$nseries[[measure]])
})
ours <- bind_rows(lapply(our_results, `[[`, "summary")) |>
  bind_rows(baselines |>
    transmute(year = cnst$jumpoff, measure,
              lower = our_baseline, median = our_baseline, upper = our_baseline))

our_paths <- bind_rows(lapply(our_results, `[[`, "paths")) |>
  bind_rows(bind_rows(lapply(seq_len(config$figspec$forecast$npaths), function(sim) {
    baselines |> transmute(year = cnst$jumpoff, measure, sim = sim, value = our_baseline)
  }))) |>
  left_join(baselines, by = "measure", relationship = "many-to-one")

# Align WPP dates and units ------------------------------------------------

wpp_raw <- read_csv(paths$input$wpp, show_col_types = FALSE)
stopifnot(
  all(wpp_raw$LocID == 246),
  all(wpp_raw$Variant == "Medium"),
  !anyDuplicated(wpp_raw$Time),
  all(seq.int(cnst$jumpoff, cnst$target + 1) %in% wpp_raw$Time)
)
wpp <- bind_rows(
  transmute(wpp_raw, year = Time - 1L, measure = "population",
            wpp = 1000 * TPopulation1Jan),
  transmute(wpp_raw, year = Time, measure = "births", wpp = 1000 * Births),
  transmute(wpp_raw, year = Time, measure = "deaths", wpp = 1000 * Deaths),
  transmute(wpp_raw, year = Time, measure = "netmigration", wpp = 1000 * NetMigrations)
) |>
  filter(year %in% cnst$years)
stopifnot(
  !anyNA(wpp),
  all(is.finite(wpp$wpp)),
  !anyDuplicated(wpp[c("year", "measure")]),
  nrow(wpp) == length(cnst$years) * length(cnst$measures)
)
wpp_baselines <- wpp |>
  filter(year == cnst$jumpoff) |>
  transmute(measure, wpp_baseline = wpp)

# Assemble level and baseline-change comparisons ---------------------------

comparison <- ours |>
  inner_join(wpp, by = c("year", "measure"), relationship = "one-to-one") |>
  left_join(baselines, by = "measure", relationship = "many-to-one") |>
  left_join(wpp_baselines, by = "measure", relationship = "many-to-one") |>
  mutate(
    difference = median - wpp,
    wpp_inside_interval = wpp >= lower & wpp <= upper,
    lower_change = lower - our_baseline,
    median_change = median - our_baseline,
    upper_change = upper - our_baseline,
    wpp_change = wpp - wpp_baseline,
    change_difference = median_change - wpp_change,
    wpp_change_inside_interval = wpp_change >= lower_change &
      wpp_change <= upper_change
  ) |>
  arrange(match(measure, cnst$measures), year)
stopifnot(
  !anyNA(comparison),
  all(comparison$lower <= comparison$median),
  all(comparison$median <= comparison$upper),
  all(comparison$median_change[comparison$year == cnst$jumpoff] == 0),
  all(comparison$wpp_change[comparison$year == cnst$jumpoff] == 0)
)

# Plot --------------------------------------------------------------------

PlotComparison <- function(data, draws = our_paths, change = FALSE) {
  if (change) {
    data <- data |>
      mutate(lower = lower_change, median = median_change,
             upper = upper_change, wpp = wpp_change)
    draws <- mutate(draws, value = value - our_baseline)
  }
  data <- data |>
    mutate(measure = factor(measure, levels = cnst$measures, labels = cnst$labels))
  draws <- draws |>
    mutate(measure = factor(measure, levels = cnst$measures, labels = cnst$labels))
  ggplot(data, aes(year)) +
    geom_ribbon(aes(ymin = lower, ymax = upper), fill = cnst$colors$pi) +
    geom_line(data = draws, aes(y = value, group = sim),
              color = cnst$colors$ours, alpha = 0.3, linewidth = 0.2) +
    geom_line(aes(y = median, color = "Our projection"), linewidth = 0.5) +
    geom_line(aes(y = wpp, color = "WPP 2024 medium"), linewidth = 0.5,
              linetype = "dashed") +
    facet_wrap(~measure, ncol = 2, scales = "free_y") +
    scale_color_manual(values = c("Our projection" = cnst$colors$ours,
                                 "WPP 2024 medium" = cnst$colors$wpp)) +
    scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
    labs(
      x = "Year", y = if (change) "Change in persons / annual events" else
        "Persons / annual events", color = NULL,
      caption = paste(
        "Source: Statistics Finland, tables 11rd, 12dy, 12ds, 12ag and 11a7; UN WPP 2024 medium.",
        ForecastLabel(config), "Dashed: WPP medium trajectory.",
        "Population: 31 December, aligned to WPP 1 January of the next year.",
        sprintf("Our %d baseline is observed; WPP uses its own baseline.", cnst$jumpoff),
        "Agreement with WPP is not predictive accuracy.", sep = "\n"
      )
    ) +
    MyGGplotTheme() +
    theme(legend.position = "bottom")
}
levels <- PlotComparison(comparison)
changes <- PlotComparison(comparison, change = TRUE) +
  geom_hline(yintercept = 0, color = "grey50", linetype = "dotted", linewidth = 0.3)

# Export ------------------------------------------------------------------

write_csv(comparison, paths$output$comparison)
ExportSVG(levels, paths$output$levels,
          width = config$figspec$dimensions$width, height = 150)
ExportSVG(changes, paths$output$changes,
          width = config$figspec$dimensions$width, height = 150)
