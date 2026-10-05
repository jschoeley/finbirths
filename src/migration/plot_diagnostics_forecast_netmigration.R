# Diagnose the Markov-shock forecast of Finnish international net migration.
#
# Read the saved fit rather than refitting. Show robust shock detection,
# baseline factors, residuals, shock allocation, and simulated shock episodes.
# Forecast displays show medians, 80% intervals, and ten coherent paths.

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
  model = "./out/migration-diagnostic-model-agegroup_sex.rds",
  forecast = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  diagnostics = "./out/migration-diagnostic-model_%s-agegroup_sex.svg",
  paths = "./out/migration-forecast-netmigration_paths-agegroup_sex.svg"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# fitted Markov-shock model
model <- readRDS(paths$input$model)

# constants specific to this analysis
cnst <- within(list(), {
  age_groups <- model$cnst$age_groups
  age_labels <- c(age_groups[-length(age_groups)], "75+")
  npath <- config$figspec$forecast$npaths
  colors <- unlist(config$figspec$colors$sex)
  source <- "Source: Statistics Finland, table 11a7; fitted Markov-shock model and simulations."
})

# Prepare diagnostics -----------------------------------------------------

years <- model$detection$year
series <- model$observed |>
  filter(year == min(year)) |>
  transmute(
    age = factor(age, levels = cnst$age_groups, labels = cnst$age_labels),
    sex = recode(as.character(sex), Males = "Male", Females = "Female")
  )
variance <- tibble(
  component = seq_along(model$variance),
  share = model$variance
)
loadings <- bind_rows(lapply(seq_len(ncol(model$loadings)), function(k) {
  mutate(series, factor = paste("Factor", k), loading = model$loadings[, k])
}))
factors <- bind_rows(lapply(seq_len(ncol(model$scores)), function(k) {
  tibble(year = years, factor = paste("Factor", k), score = model$scores[, k])
}))
innovations <- bind_rows(lapply(seq_len(ncol(model$innovations)), function(k) {
  tibble(
    year = model$innovation_years,
    factor = paste("Factor", k),
    innovation = model$innovations[, k]
  )
}))
residuals <- tibble(
  year = rep(model$normal_years, nrow(series)),
  age = rep(series$age, each = length(model$normal_years)),
  sex = rep(series$sex, each = length(model$normal_years)),
  residual = as.vector(model$residuals)
)
shock_allocation <- mutate(series, excess = model$shock_excess)

state_paths <- as.data.frame(as.table(model$sim_states)) |>
  transmute(
    year = rep(
      model$config$forecast$jumpoff + seq_len(nrow(model$sim_states)),
      ncol(model$sim_states)
    ),
    sim = rep(seq_len(ncol(model$sim_states)), each = nrow(model$sim_states)),
    shock = Freq
  )
state_probability <- state_paths |>
  group_by(year) |>
  summarise(probability = mean(shock), .groups = "drop")
# Conditional probability accounts for the observed jump-off state.
stationary_probability <- model$cnst$p_enter /
  (model$cnst$p_enter + model$cnst$p_exit)
state_probability$expected <- stationary_probability +
  (tail(model$detection$shock, 1) - stationary_probability) *
    (1 - model$cnst$p_enter - model$cnst$p_exit)^seq_len(nrow(
      state_probability
    ))

# Diagnostic plots --------------------------------------------------------

plot_detection <- ggplot(model$detection, aes(year, factor1)) +
  geom_line(linewidth = 0.4) +
  geom_line(aes(y = trend), linetype = "dashed") +
  geom_point(
    data = subset(model$detection, shock),
    colour = cnst$colors["Female"],
    size = 2
  ) +
  labs(
    caption = paste(cnst$source,
                    "Oriented first PC; dashed robust trend; flagged years highlighted."),
    x = "Year",
    y = "Factor 1"
  ) +
  MyGGplotTheme()
plot_z <- ggplot(model$detection, aes(year, shock_z)) +
  geom_hline(yintercept = c(2.5, 3.5), colour = "grey60", linetype = "dotted") +
  geom_hline(yintercept = model$config$migration$shock_z, linetype = "dashed") +
  geom_line(linewidth = 0.4) +
  geom_point(size = 1) +
  labs(
    caption = paste(cnst$source,
                    "Threshold z > 3; dotted thresholds 2.5 and 3.5 (not p-values)."),
    x = "Year",
    y = "Robust residual z score"
  ) +
  MyGGplotTheme()
plot_variance <- ggplot(variance, aes(component, share)) +
  geom_col(fill = config$figspec$colors$forecast$median) +
  labs(
    caption = paste(cnst$source,
                    "Normal-year PCA; only the first two components enter the baseline model."),
    x = "Component",
    y = "Proportion"
  ) +
  MyGGplotTheme()
plot_factors <- ggplot(factors, aes(year, score)) +
  geom_line(linewidth = 0.4) +
  facet_wrap(~factor, ncol = 1, scales = "free_y") +
  labs(
    caption = paste(
      cnst$source, "Stationary AR coefficients:",
      paste(round(model$ar, 3), collapse = ", ")
    ),
    x = "Year",
    y = "Factor score (counterfactual during shocks)"
  ) +
  MyGGplotTheme()
plot_loadings <- ggplot(
  loadings,
  aes(age, loading, colour = sex, group = sex)
) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~factor, ncol = 1) +
  scale_colour_manual(values = cnst$colors) +
  labs(
    caption = paste(cnst$source, "Baseline age-sex factor loadings."),
    x = "Age group",
    y = "Loading",
    colour = "Sex"
  ) +
  MyGGplotTheme() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )
plot_innovations <- ggplot(innovations, aes(year, innovation)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
  geom_point() +
  facet_wrap(~factor, ncol = 1, scales = "free_y") +
  labs(
    caption = paste(cnst$source,
                    "Consecutive normal-year pairs only; excluded years are not bridged."),
    x = "Year",
    y = "Innovation"
  ) +
  MyGGplotTheme()
plot_residuals <- ggplot(residuals, aes(year, age, fill = residual)) +
  geom_tile() +
  facet_wrap(~sex, ncol = 1) +
  scale_fill_gradient2(
    low = cnst$colors["Male"],
    mid = "white",
    high = cnst$colors["Female"]
  ) +
  labs(
    caption = paste(cnst$source,
                    "Residuals in normal-year series standard deviations; shock years omitted."),
    x = "Year",
    y = "Age group",
    fill = "Residual"
  ) +
  MyGGplotTheme()
plot_allocation <- ggplot(
  shock_allocation,
  aes(age, excess, colour = sex, group = sex)
) +
  geom_line() +
  geom_point(size = 1) +
  scale_colour_manual(values = cnst$colors) +
  labs(
    caption = paste(
      cnst$source, "Fixed additional annual net migration:",
      round(model$shock_magnitude)
    ),
    x = "Age group",
    y = "Additional migrants",
    colour = "Sex"
  ) +
  MyGGplotTheme() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )
plot_states <- ggplot(
  filter(state_paths, sim <= 50),
  aes(year, sim, fill = shock)
) +
  geom_tile() +
  scale_fill_manual(
    values = c(
      "FALSE" = "grey95",
      "TRUE" = config$figspec$colors$forecast$median
    )
  ) +
  labs(
    caption = paste(cnst$source,
                    "First 50 paths; expected shock duration 2 years, onset interval 20 years."),
    x = "Year",
    y = "Simulation",
    fill = "Shock"
  ) +
  MyGGplotTheme()
plot_probability <- ggplot(state_probability, aes(year, probability)) +
  geom_line() +
  geom_line(aes(y = expected), linetype = "dashed") +
  geom_hline(
    yintercept = stationary_probability,
    colour = "grey60",
    linetype = "dotted"
  ) +
  labs(
    caption = paste(cnst$source,
                    "Simulated proportion; dashed conditional expectation; dotted long-run probability."),
    x = "Year",
    y = "Probability"
  ) +
  MyGGplotTheme()

# Individual paths and baseline comparison --------------------------------

forecast <- read_csv(paths$input$forecast, show_col_types = FALSE) |>
  mutate(
    age = factor(age, levels = cnst$age_groups, labels = cnst$age_labels),
    sex = recode(sex, Males = "Male", Females = "Female")
  )
observed <- model$observed |>
  mutate(
    age = factor(age, levels = cnst$age_groups, labels = cnst$age_labels),
    sex = recode(as.character(sex), Males = "Male", Females = "Female")
  )
forecast_median <- forecast |>
  group_by(year, age, sex) |>
  SummariseForecast("netmigration", config$figspec$forecast$probs)
forecast_paths <- filter(forecast, sim <= cnst$npath)
# Connect each path to the observed jump-off; forecast values are unchanged.
jumpoff <- filter(observed, year == model$config$forecast$jumpoff)
forecast_paths <- bind_rows(
  forecast_paths,
  bind_rows(lapply(seq_len(cnst$npath), function(i) mutate(jumpoff, sim = i)))
)
forecast_median <- bind_rows(
  forecast_median,
  jumpoff |> transmute(year, age, sex, median = netmigration,
                        lower = netmigration, upper = netmigration)
)
plot_paths <- ggplot() +
  geom_ribbon(data = forecast_median,
              aes(year, ymin = lower, ymax = upper, fill = sex), alpha = 0.2) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
  geom_line(
    data = forecast_paths,
    aes(year, netmigration, colour = sex, group = interaction(sex, sim)),
    alpha = 0.15,
    linewidth = 0.2
  ) +
  geom_line(
    data = forecast_median,
    aes(year, median, colour = sex),
    linewidth = 0.5
  ) +
  geom_line(
    data = observed,
    aes(year, netmigration, colour = sex),
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = model$config$forecast$jumpoff,
    colour = "grey60",
    linetype = "dotted"
  ) +
  facet_wrap(~age, ncol = 4, scales = "free_y", labeller = label_both) +
  scale_colour_manual(values = cnst$colors) +
  scale_fill_manual(values = cnst$colors) +
  labs(
    x = "Year",
    y = "Net migration",
    colour = "Sex", fill = "Sex",
    caption = paste(cnst$source, ForecastLabel(config), "Not a backtest.", sep = "\n")
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")
totals <- state_paths |>
  mutate(
    baseline = as.vector(model$sim_baseline),
    total = baseline + shock * model$shock_magnitude
  )
total_draws <- totals |>
  tidyr::pivot_longer(c(baseline, total), names_to = "component", values_to = "netmigration")
total_summary <- total_draws |>
  group_by(year, component) |>
  SummariseForecast("netmigration", config$figspec$forecast$probs)
plot_totals <- ggplot(total_summary, aes(year, median, colour = component, fill = component)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), colour = NA, alpha = 0.2) +
  geom_line(data = filter(total_draws, sim <= cnst$npath),
            aes(y = netmigration, group = sim), alpha = 0.3, linewidth = 0.2) +
  geom_line(linewidth = 0.5) +
  facet_wrap(~component, ncol = 2,
             labeller = as_labeller(c(baseline = "Ordinary baseline", total = "Including shock excess"))) +
  scale_colour_manual(values = c(baseline = "grey50", total = config$figspec$colors$forecast$median)) +
  scale_fill_manual(values = c(baseline = "grey50", total = config$figspec$colors$forecast$median)) +
  labs(
    caption = paste(cnst$source, ForecastLabel(config), sep = "\n"),
    x = "Year", y = "Net migration"
  ) +
  MyGGplotTheme(show_legend = FALSE)

# Export ------------------------------------------------------------------

diagnostics <- list(
  detection = plot_detection,
  z = plot_z,
  variance = plot_variance,
  factors = plot_factors,
  loadings = plot_loadings,
  innovations = plot_innovations,
  residuals = plot_residuals,
  allocation = plot_allocation,
  states = plot_states,
  probability = plot_probability,
  totals = plot_totals
)
for (name in names(diagnostics)) {
  ExportSVG(
    diagnostics[[name]],
    sprintf(paths$output$diagnostics, name),
    width = config$figspec$dimensions$width,
    height = 140
  )
}
ExportSVG(
  plot_paths,
  paths$output$paths,
  width = config$figspec$dimensions$width,
  height = 200
)
