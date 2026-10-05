# Plot observed and forecast national age- and sex-specific death rates.
#
# Show Lee-Carter medians, pointwise 80% prediction intervals, and ten paths.
# Derive period life expectancy at birth separately for each rate schedule.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(ggplot2)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  deaths = "./dat/mortality/finnish_deaths_by_age_sex_year.csv",
  population = "./dat/population/finnish_population_by_age_year_sex.csv",
  forecast = "./out/mortality-forecast-asdr-age_sex.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  asdr = "./out/mortality-forecast-asdr-age_sex.svg",
  life_expectancy = "./out/mortality-forecast-life_expectancy-sex.svg"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  ages <- 0:100
  selected_ages <- c(0, 1, 20, 40, 60, 80, 100)
  sexes <- c("Male", "Female")
})

# Prepare observed rates --------------------------------------------------

exposures <- read_csv(paths$input$population, show_col_types = FALSE) |>
  arrange(sex, age, year) |>
  group_by(sex, age) |>
  mutate(exposure = (lag(population) + population) / 2) |>
  ungroup() |>
  select(year, age, sex, exposure)

observed_counts <- read_csv(paths$input$deaths, show_col_types = FALSE) |>
  inner_join(exposures, by = c("year", "age", "sex")) |>
  filter(year <= config$forecast$jumpoff) |>
  mutate(
    sex = recode(sex, Males = "Male", Females = "Female"),
    sex = factor(sex, levels = cnst$sexes)
  )

observed <- observed_counts |>
  filter(age %in% cnst$ages) |>
  transmute(year, age, sex, asdr = deaths / exposure)

observed_life_rates <- observed_counts |>
  mutate(age = pmin(age, max(cnst$ages))) |>
  group_by(year, age, sex) |>
  summarise(
    deaths = sum(deaths),
    exposure = sum(exposure),
    .groups = "drop"
  ) |>
  mutate(asdr = deaths / exposure)

stopifnot(
  !anyNA(observed),
  !anyNA(observed_life_rates),
  !anyDuplicated(observed[c("year", "age", "sex")]),
  !anyDuplicated(observed_life_rates[c("year", "age", "sex")]),
  all(observed$asdr >= 0),
  all(observed_life_rates$asdr >= 0),
  all(table(observed$year, observed$sex) == length(cnst$ages)),
  all(
    table(observed_life_rates$year, observed_life_rates$sex) ==
      length(cnst$ages)
  )
)

# Summarise forecast rates ------------------------------------------------

forecast <- read_csv(paths$input$forecast, show_col_types = FALSE) |>
  mutate(sex = recode(sex, Males = "Male", Females = "Female"))

forecast_asdr <- forecast |>
  filter(age %in% cnst$selected_ages) |>
  group_by(year, age, sex) |>
  SummariseForecast("asdr", config$figspec$forecast$probs)

jumpoff_asdr <- observed |>
  filter(
    year == config$forecast$jumpoff,
    age %in% cnst$selected_ages
  ) |>
  transmute(year, age, sex, median = asdr, lower = asdr, upper = asdr)

forecast_asdr <- bind_rows(jumpoff_asdr, forecast_asdr) |>
  mutate(sex = factor(sex, levels = cnst$sexes)) |>
  arrange(age, sex, year)

asdr_paths <- filter(forecast, age %in% cnst$selected_ages,
                     sim <= config$figspec$forecast$npaths) |>
  bind_rows(bind_rows(lapply(seq_len(config$figspec$forecast$npaths), function(sim) {
    jumpoff_asdr |> transmute(year, age, sex, asdr = median, sim = sim)
  })))

# Calculate life expectancy -----------------------------------------------

observed_life_expectancy <- observed_life_rates |>
  arrange(sex, year, age) |>
  group_by(year, sex) |>
  mutate(
    survivors = exp(-lag(cumsum(asdr), default = 0)),
    person_years = if_else(
      age < max(cnst$ages),
      survivors * if_else(asdr == 0, 1, -expm1(-asdr) / asdr),
      survivors / asdr
    )
  ) |>
  summarise(e0 = sum(person_years), .groups = "drop")

life_expectancy_draws <- forecast |>
  arrange(sex, sim, year, age) |>
  group_by(year, sex, sim) |>
  mutate(
    survivors = exp(-lag(cumsum(asdr), default = 0)),
    person_years = if_else(
      age < max(cnst$ages),
      survivors * if_else(asdr == 0, 1, -expm1(-asdr) / asdr),
      survivors / asdr
    )
  ) |>
  summarise(e0 = sum(person_years), .groups = "drop")
forecast_life_expectancy <- life_expectancy_draws |>
  group_by(year, sex) |>
  SummariseForecast("e0", config$figspec$forecast$probs)

jumpoff_life_expectancy <- observed_life_expectancy |>
  filter(year == config$forecast$jumpoff) |>
  transmute(year, sex, median = e0, lower = e0, upper = e0)

forecast_life_expectancy <- bind_rows(
  jumpoff_life_expectancy,
  forecast_life_expectancy
) |>
  mutate(sex = factor(sex, levels = cnst$sexes)) |>
  arrange(sex, year)

life_expectancy_paths <- filter(life_expectancy_draws, sim <= config$figspec$forecast$npaths) |>
  bind_rows(bind_rows(lapply(seq_len(config$figspec$forecast$npaths), function(sim) {
    jumpoff_life_expectancy |> transmute(year, sex, e0 = median, sim = sim)
  })))

stopifnot(
  all(is.finite(observed_life_expectancy$e0)),
  all(is.finite(forecast_life_expectancy$median)),
  all(is.finite(forecast_life_expectancy$lower)),
  all(is.finite(forecast_life_expectancy$upper))
)

# Plot --------------------------------------------------------------------

plot_forecast_asdr <-
  ggplot() +
  geom_ribbon(
    data = forecast_asdr,
    aes(x = year, ymin = lower, ymax = upper, fill = sex),
    alpha = 0.2
  ) +
  geom_line(
    data = asdr_paths, aes(year, asdr, colour = sex, group = interaction(sex, sim)),
    alpha = 0.3, linewidth = 0.2
  ) +
  geom_line(
    data = observed |> filter(age %in% cnst$selected_ages, asdr > 0),
    aes(x = year, y = asdr, colour = sex, linetype = "Observed"),
    linewidth = 0.4
  ) +
  geom_line(
    data = forecast_asdr,
    aes(x = year, y = median, colour = sex, linetype = "Forecast median"),
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = config$forecast$jumpoff,
    colour = "grey60",
    linetype = "dotted"
  ) +
  facet_wrap(~age, ncol = 3, labeller = label_both) +
  scale_y_log10() +
  scale_colour_manual(values = unlist(config$figspec$colors$sex)) +
  scale_fill_manual(values = unlist(config$figspec$colors$sex)) +
  scale_linetype_manual(
    values = c("Observed" = "solid", "Forecast median" = "dashed")
  ) +
  labs(
    x = "Year",
    y = "ASDR (log scale)",
    colour = "Sex",
    fill = "Sex",
    linetype = NULL,
    caption = paste(
      "Source: Statistics Finland, tables 12ag and 11rd; Lee-Carter forecasts.",
      ForecastLabel(config), sep = "\n"
    )
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

plot_forecast_life_expectancy <-
  ggplot() +
  geom_ribbon(
    data = forecast_life_expectancy,
    aes(x = year, ymin = lower, ymax = upper, fill = sex),
    alpha = 0.2
  ) +
  geom_line(
    data = life_expectancy_paths, aes(year, e0, colour = sex, group = interaction(sex, sim)),
    alpha = 0.3, linewidth = 0.2
  ) +
  geom_line(
    data = observed_life_expectancy,
    aes(x = year, y = e0, colour = sex, linetype = "Observed"),
    linewidth = 0.4
  ) +
  geom_line(
    data = forecast_life_expectancy,
    aes(x = year, y = median, colour = sex, linetype = "Forecast median"),
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = config$forecast$jumpoff,
    colour = "grey60",
    linetype = "dotted"
  ) +
  scale_colour_manual(values = unlist(config$figspec$colors$sex)) +
  scale_fill_manual(values = unlist(config$figspec$colors$sex)) +
  scale_linetype_manual(
    values = c("Observed" = "solid", "Forecast median" = "dashed")
  ) +
  labs(
    x = "Year",
    y = "Years",
    colour = "Sex",
    fill = "Sex",
    linetype = NULL,
    caption = paste(
      "Source: Statistics Finland, tables 12ag and 11rd; Lee-Carter forecasts.",
      ForecastLabel(config), "Age 100 is the terminal open interval.", sep = "\n"
    )
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

# Export ------------------------------------------------------------------

ExportSVG(
  plot_forecast_asdr,
  paths$output$asdr,
  width = config$figspec$dimensions$width,
  height = 180
)

ExportSVG(
  plot_forecast_life_expectancy,
  paths$output$life_expectancy,
  width = config$figspec$dimensions$width,
  height = 110
)
