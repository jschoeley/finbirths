# Plot national population projections and demographic components.
#
# Sum within each simulation before calculating total medians and pointwise
# 80% intervals. Show ten paths and age profiles at selected projection years.
# Reconstruct single-age migration using the projection's fixed age weights.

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
  population = "./out/population-projection-population-age_sex.csv",
  deaths = "./out/mortality-projection-deaths-age_sex.csv",
  births = "./out/fertility-projection-births-maternal_age.csv",
  migration = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  initial = "./dat/population/finnish_population_by_age_year_sex.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  totals = "./out/population-projection-components-total.svg",
  population = "./out/population-projection-population-age_sex.svg",
  deaths = "./out/population-projection-deaths-age_sex.svg",
  births = "./out/population-projection-births-maternal_age.svg",
  migration = "./out/population-projection-netmigration-age_sex.svg"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  years <- c(2030, 2040, 2050)
  measures <- c(
    "Population size",
    "Annual births",
    "Annual deaths",
    "Annual net migration"
  )
  colors <- unlist(config$figspec$colors$sex)
  interval_label <- ForecastLabel(config)
  profile_label <- ForecastLabel(config)
  source <- "Source: Statistics Finland, tables 11rd, 12ds, 12ag and 11a7; our stochastic projections."
})

# Prepare projection summaries --------------------------------------------

SummariseIntervals <- function(data) {
  SummariseForecast(data, "value", config$figspec$forecast$probs)
}

ReadProjection <- function(path, measure, age_column = "age") {
  data <- read_csv(path, show_col_types = FALSE)
  names(data)[names(data) == measure] <- "value"
  names(data)[names(data) == age_column] <- "age"
  if (!"sex" %in% names(data)) {
    data$sex <- "Females"
  }
  stopifnot(
    !anyNA(data),
    all(is.finite(data$value)),
    all(data$value >= 0),
    !anyDuplicated(data[c("year", "sim", "age", "sex")]),
    all(cnst$years %in% data$year),
    all(data$year == config$forecast$jumpoff + data$h),
    setequal(data$sim, seq_len(config$simulations$nsim))
  )
  list(
    totals = data |>
      group_by(year, sim) |>
      summarise(value = sum(value), .groups = "drop"),
    ages = data |>
      filter(year %in% cnst$years) |>
      group_by(year, age, sex) |>
      SummariseIntervals(),
    paths = data |>
      filter(year %in% cnst$years, sim <= config$figspec$forecast$npaths)
  )
}

population <- ReadProjection(paths$input$population, "population")
deaths <- ReadProjection(paths$input$deaths, "deaths")
births <- ReadProjection(paths$input$births, "births", "maternal_age")

# Reconstruct the migration used in each projection ------------------------

initial <- read_csv(paths$input$initial, show_col_types = FALSE) |>
  filter(year == config$forecast$jumpoff) |>
  mutate(age = pmin(age, 100)) |>
  group_by(age, sex) |>
  summarise(population = sum(population), .groups = "drop")
weights <- initial |>
  mutate(age_group = pmin(5 * (age %/% 5), 75)) |>
  group_by(age_group, sex) |>
  mutate(weight = population / sum(population)) |>
  ungroup() |>
  select(age, age_group, sex, weight)
stopifnot(
  !anyNA(weights),
  all(is.finite(weights$weight)),
  all(weights$weight >= 0)
)

migration_draws <- read_csv(paths$input$migration, show_col_types = FALSE) |>
  transmute(year, sim, age_group = parse_number(age), sex, value = netmigration)
stopifnot(
  !anyNA(migration_draws),
  all(is.finite(migration_draws$value)),
  setequal(migration_draws$sim, seq_len(config$simulations$nsim)),
  !anyDuplicated(migration_draws[c("year", "sim", "age_group", "sex")]),
  nrow(migration_draws) == 16 * 2 * config$forecast$h * config$simulations$nsim
)
migration_totals <- migration_draws |>
  group_by(year, sim) |>
  summarise(value = sum(value), .groups = "drop")

# Positive fixed weights allow quantiles to be scaled after summarising each
# age group, without materialising another 10-million-row single-age table.
migration_ages <- migration_draws |>
  filter(year %in% cnst$years) |>
  group_by(year, age_group, sex) |>
  SummariseIntervals() |>
  inner_join(
    weights,
    by = c("age_group", "sex"),
    relationship = "many-to-many"
  ) |>
  mutate(across(c(median, lower, upper), ~ .x * weight))

migration_paths <- migration_draws |>
  filter(year %in% cnst$years, sim <= config$figspec$forecast$npaths) |>
  inner_join(weights, by = c("age_group", "sex"), relationship = "many-to-many") |>
  mutate(value = value * weight)

# Check that these migration draws match the projection's national balance.
balance <- population$totals |>
  rename(population = value) |>
  inner_join(rename(births$totals, births = value), by = c("year", "sim")) |>
  inner_join(rename(deaths$totals, deaths = value), by = c("year", "sim")) |>
  inner_join(
    rename(migration_totals, migration = value),
    by = c("year", "sim")
  ) |>
  arrange(sim, year) |>
  group_by(sim) |>
  mutate(
    error = population -
      lag(population, default = sum(initial$population)) -
      births +
      deaths -
      migration
  ) |>
  ungroup()
stopifnot(
  nrow(balance) == config$forecast$h * config$simulations$nsim,
  all(abs(balance$error) < 1e-6)
)

total_draws <- bind_rows(
  mutate(population$totals, measure = cnst$measures[1]),
  mutate(births$totals, measure = cnst$measures[2]),
  mutate(deaths$totals, measure = cnst$measures[3]),
  mutate(migration_totals, measure = cnst$measures[4])
)
totals <- total_draws |>
  group_by(year, measure) |>
  SummariseIntervals() |>
  mutate(measure = factor(measure, levels = cnst$measures))

# Plot totals -------------------------------------------------------------

Thousands <- function(x) {
  format(x / 1000, trim = TRUE, big.mark = ",", scientific = FALSE)
}

plot_totals <- ggplot(totals, aes(year, median)) +
  geom_hline(
    data = data.frame(
      measure = factor(cnst$measures[4], levels = cnst$measures),
      zero = 0
    ),
    aes(yintercept = zero),
    colour = "grey60",
    linetype = "dotted"
  ) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    fill = config$figspec$colors$forecast$pi
  ) +
  geom_line(data = filter(total_draws, sim <= config$figspec$forecast$npaths),
            aes(y = value, group = sim),
            colour = config$figspec$colors$forecast$median, alpha = 0.3, linewidth = 0.2) +
  geom_line(colour = config$figspec$colors$forecast$median, linewidth = 0.5) +
  facet_wrap(~measure, ncol = 2, scales = "free_y") +
  scale_y_continuous(labels = Thousands) +
  labs(
    x = "Year",
    y = "People (thousands)",
    caption = paste(cnst$source, cnst$interval_label,
                    "Population: year-end stocks. Births, deaths, and net migration: annual flows.",
                    sep = "\n")
  ) +
  MyGGplotTheme()

# Population and death pyramids -------------------------------------------

PlotPyramid <- function(data, draws, caption) {
  data <- data |>
    mutate(
      sex = factor(
        recode(sex, Males = "Male", Females = "Female"),
        levels = c("Male", "Female")
      ),
      centre = if_else(sex == "Male", -median, median),
      left = if_else(sex == "Male", -upper, lower),
      right = if_else(sex == "Male", -lower, upper)
    ) |>
    arrange(year, sex, age)
  draws <- draws |>
    mutate(sex = factor(recode(sex, Males = "Male", Females = "Female"),
                        levels = c("Male", "Female")),
           centre = if_else(sex == "Male", -value, value)) |>
    arrange(year, sex, sim, age)
  bound <- max(c(data$upper, draws$value)) * 1.05
  ggplot(data, aes(y = age, colour = sex, group = sex)) +
    geom_ribbon(aes(xmin = left, xmax = right, fill = sex), orientation = "y",
                colour = NA, alpha = 0.2) +
    geom_path(data = draws, aes(x = centre, group = interaction(sex, sim)),
              alpha = 0.3, linewidth = 0.2) +
    geom_path(aes(x = centre), linewidth = 0.5) +
    geom_vline(xintercept = 0, colour = "grey60") +
    facet_wrap(~year, nrow = 1) +
    scale_x_continuous(
      limits = c(-bound, bound),
      labels = function(x) Thousands(abs(x)),
      n.breaks = 5
    ) +
    scale_y_continuous(
      breaks = seq(0, 100, 20),
      labels = c(0, 20, 40, 60, 80, "100+")
    ) +
    scale_colour_manual(values = cnst$colors) +
    scale_fill_manual(values = cnst$colors) +
    labs(
      x = "People (thousands); males left, females right",
      y = "Age",
      colour = "Sex", fill = "Sex",
      caption = paste(cnst$source, cnst$profile_label, caption, sep = "\n")
    ) +
    MyGGplotTheme(axis = "xy") +
    theme(legend.position = "bottom")
}
plot_population <- PlotPyramid(
  population$ages, population$paths,
  "Year-end population; age 100 represents the open 100+ class."
)
plot_deaths <- PlotPyramid(
  deaths$ages, deaths$paths,
  "Beginning-year age; newborn deaths included at age 0. Age 100 denotes 100+."
)

# Births by maternal age ---------------------------------------------------

plot_births <- ggplot(
  arrange(births$ages, year, age),
  aes(y = age, group = year)
) +
  geom_ribbon(aes(xmin = lower, xmax = upper), orientation = "y",
              fill = config$figspec$colors$forecast$pi) +
  geom_path(data = arrange(births$paths, year, sim, age),
            aes(x = value, group = sim), colour = cnst$colors["Female"],
            alpha = 0.3, linewidth = 0.2) +
  geom_path(aes(x = median), colour = cnst$colors["Female"], linewidth = 0.5) +
  facet_wrap(~year, nrow = 1) +
  scale_x_continuous(labels = Thousands, n.breaks = 4) +
  scale_y_continuous(breaks = seq(15, 49, 5)) +
  labs(
    x = "Annual births (thousands)",
    y = "Maternal age",
    caption = paste(cnst$source, cnst$profile_label,
                    "Mother's beginning-year age; both newborn sexes combined.", sep = "\n")
  ) +
  MyGGplotTheme(axis = "xy")

# Signed net migration by age and sex -------------------------------------

migration_ages <- migration_ages |>
  mutate(
    sex = factor(
      recode(sex, Males = "Male", Females = "Female"),
      levels = c("Male", "Female")
    )
  ) |>
  arrange(year, sex, age)
migration_paths <- migration_paths |>
  mutate(sex = factor(recode(sex, Males = "Male", Females = "Female"),
                      levels = c("Male", "Female"))) |>
  arrange(year, sex, sim, age)
plot_migration <- ggplot(
  migration_ages,
  aes(y = age, colour = sex, group = sex)
) +
  geom_ribbon(aes(xmin = lower, xmax = upper, fill = sex), orientation = "y",
              colour = NA, alpha = 0.2) +
  geom_path(data = migration_paths, aes(x = value, group = interaction(sex, sim)),
            alpha = 0.3, linewidth = 0.2) +
  geom_path(aes(x = median), linewidth = 0.5) +
  geom_vline(xintercept = 0, colour = "grey40", linetype = "dotted") +
  facet_grid(sex ~ year) +
  scale_x_continuous(labels = Thousands, n.breaks = 4) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    labels = c(0, 20, 40, 60, 80, "100+")
  ) +
  scale_colour_manual(values = cnst$colors) +
  scale_fill_manual(values = cnst$colors) +
  labs(
    x = "Annual net migration (thousands; signed)",
    y = "Age",
    caption = paste(cnst$source, cnst$profile_label,
                    "Fixed 2025 within-group age shares. Negative values: net emigration; age 100: 100+.",
                    sep = "\n")
  ) +
  MyGGplotTheme(axis = "xy", show_legend = FALSE)

# Export ------------------------------------------------------------------

ExportSVG(
  plot_totals,
  paths$output$totals,
  width = config$figspec$dimensions$width,
  height = 150
)
ExportSVG(
  plot_population,
  paths$output$population,
  width = config$figspec$dimensions$width,
  height = 140
)
ExportSVG(
  plot_deaths,
  paths$output$deaths,
  width = config$figspec$dimensions$width,
  height = 140
)
ExportSVG(
  plot_births,
  paths$output$births,
  width = config$figspec$dimensions$width,
  height = 130
)
ExportSVG(
  plot_migration,
  paths$output$migration,
  width = config$figspec$dimensions$width,
  height = 200
)
