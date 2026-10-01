# Forecast Finnish international net migration with a Markov-shock model.
#
# Detect shock years using robust trend residuals of the oriented first
# principal component. Refit two baseline factors excluding shock years.
# Simulate mean-reverting AR(1) factors and fixed positive age-sex excesses
# during two-state Markov shock episodes.

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)
library(robustbase)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  netmigration = "./dat/migration/finnish_netmigration_by_age_year_sex.csv",
  config.yaml = "./cfg/config.yaml"
)
paths$output <- list(
  forecast = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  model = "./out/migration-diagnostic-model-agegroup_sex.rds"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# constants specific to this analysis
cnst <- within(list(), {
  age_groups <- c(paste(seq(0, 70, 5), seq(4, 74, 5), sep = " - "), "75 -")
  sexes <- c("Males", "Females")
  nfactor <- 2
  p_enter <- 1 /
    (config$migration$onset_interval - config$migration$shock_duration)
  p_exit <- 1 / config$migration$shock_duration
})
set.seed(config$simulations$seed)

# Prepare age-sex time series ---------------------------------------------

netmigration <- read_csv(paths$input$netmigration, show_col_types = FALSE) |>
  filter(year <= config$forecast$jumpoff) |>
  mutate(
    age = factor(age, levels = cnst$age_groups),
    sex = factor(sex, levels = cnst$sexes)
  ) |>
  arrange(year, sex, age)
years <- sort(unique(netmigration$year))
nseries <- length(cnst$age_groups) * length(cnst$sexes)
stopifnot(
  length(years) >= 4,
  max(years) == config$forecast$jumpoff,
  all(diff(years) == 1),
  !anyNA(netmigration),
  all(is.finite(netmigration$netmigration)),
  !anyDuplicated(netmigration[c("year", "age", "sex")]),
  all(table(netmigration$year) == nseries),
  config$forecast$target - config$forecast$jumpoff == config$forecast$h,
  config$forecast$h >= 1,
  config$simulations$nsim >= 1,
  cnst$p_enter > 0,
  cnst$p_enter <= 1,
  cnst$p_exit > 0,
  cnst$p_exit <= 1,
  config$migration$ar_bound > 0,
  config$migration$ar_bound < 1
)
migration_matrix <- matrix(
  netmigration$netmigration,
  ncol = nseries,
  byrow = TRUE
)

# Detect positive historical shocks ---------------------------------------

initial_pca <- prcomp(migration_matrix, center = TRUE, scale. = TRUE)
orientation <- sign(cor(initial_pca$x[, 1], rowSums(migration_matrix)))
stopifnot(is.finite(orientation), orientation != 0)
detection <- tibble(year = years, factor1 = orientation * initial_pca$x[, 1])
shock_fit <- lmrob(factor1 ~ year, data = detection)
stopifnot(
  shock_fit$converged,
  is.finite(sigma(shock_fit)),
  sigma(shock_fit) > 0
)
detection <- detection |>
  mutate(
    trend = as.numeric(predict(shock_fit)),
    shock_z = residuals(shock_fit) / sigma(shock_fit),
    shock = shock_z > config$migration$shock_z,
    episode = cumsum(shock & !lag(shock, default = FALSE)) * shock
  )
normal <- !detection$shock
# A fixed shock magnitude cannot be calibrated without a detected episode.
stopifnot(any(!normal), sum(normal) > cnst$nfactor + 1)

# Estimate the normal-year baseline ---------------------------------------

factor_model <- prcomp(migration_matrix[normal, ], center = TRUE, scale. = TRUE)
series_center <- factor_model$center
series_scale <- factor_model$scale
factor_loadings <- factor_model$rotation[, seq_len(cnst$nfactor), drop = FALSE]
standardized_migration <- sweep(migration_matrix, 2, series_center, "-") |>
  sweep(2, series_scale, "/")
factor_scores <- standardized_migration %*% factor_loadings

# Fit only consecutive normal-year pairs; do not bridge excluded episodes.
pair_end <- which(normal[-1] & normal[-length(normal)]) + 1L
stopifnot(length(pair_end) > cnst$nfactor + 1)
ar <- intercept <- numeric(cnst$nfactor)
innovations <- matrix(NA_real_, nrow = length(pair_end), ncol = cnst$nfactor)
for (k in seq_len(cnst$nfactor)) {
  previous <- factor_scores[pair_end - 1L, k]
  current <- factor_scores[pair_end, k]
  # PCA centers normal-year scores at zero. Keep that as the long-run mean:
  # a free intercept with near-unit persistence implies an unstable baseline.
  ar[k] <- optimize(
    function(phi) sum((current - phi * previous)^2),
    interval = c(-config$migration$ar_bound, config$migration$ar_bound)
  )$minimum
  innovations[, k] <- current - intercept[k] - ar[k] * previous
}
innovation_covariance <- cov(innovations)
decomposition <- eigen(innovation_covariance, symmetric = TRUE)
covariance_root <- sweep(
  decomposition$vectors,
  2,
  sqrt(pmax(decomposition$values, 0)),
  "*"
)
residuals_normal <- standardized_migration[normal, ] -
  factor_scores[normal, ] %*% t(factor_loadings)
idiosyncratic_sd <- apply(residuals_normal, 2, sd)

# Predict through shock episodes without using their observed factor scores.
# For a leading episode, initialize at the stationary factor mean.
baseline_scores <- factor_scores
for (t in seq_along(years)) {
  if (!normal[t]) {
    baseline_scores[t, ] <- if (t == 1) {
      intercept / (1 - ar)
    } else {
      intercept + ar * baseline_scores[t - 1, ]
    }
  }
}
baseline_counts <- sweep(
  baseline_scores %*% t(factor_loadings),
  2,
  series_scale,
  "*"
) |>
  sweep(2, series_center, "+")

# Average excess within episodes, then across episodes (equal episode weights).
# Truncate the pooled age-sex excess at zero, not each noisy annual residual.
episode_ids <- unique(detection$episode[!normal])
episode_excess <- vapply(
  episode_ids,
  function(episode) {
    index <- detection$episode == episode
    colMeans(
      migration_matrix[index, , drop = FALSE] -
        baseline_counts[index, , drop = FALSE]
    )
  },
  numeric(nseries)
)
shock_excess <- pmax(rowMeans(episode_excess), 0)
shock_magnitude <- sum(shock_excess)
stopifnot(
  shock_magnitude > 0,
  all(abs(ar) < 1),
  all(is.finite(c(
    intercept,
    ar,
    covariance_root,
    idiosyncratic_sd,
    shock_excess
  )))
)

# Simulate forecast paths -------------------------------------------------

factor_state <- matrix(
  baseline_scores[nrow(baseline_scores), ],
  nrow = config$simulations$nsim,
  ncol = cnst$nfactor,
  byrow = TRUE
)
shock_state <- rep(tail(detection$shock, 1), config$simulations$nsim)
sim_states <- matrix(FALSE, config$forecast$h, config$simulations$nsim)
sim_baseline <- matrix(NA_real_, config$forecast$h, config$simulations$nsim)
sim_netmigration <- array(
  NA_real_,
  dim = c(
    length(cnst$age_groups),
    config$forecast$h,
    config$simulations$nsim,
    length(cnst$sexes)
  ),
  dimnames = list(
    age = cnst$age_groups,
    h = seq_len(config$forecast$h),
    sim = seq_len(config$simulations$nsim),
    sex = cnst$sexes
  )
)
for (h in seq_len(config$forecast$h)) {
  # Transition before generating the next year's observation. An ongoing
  # jump-off episode therefore has the same exit probability as any episode.
  shock_state <- as.logical(rbinom(
    config$simulations$nsim,
    1,
    ifelse(shock_state, 1 - cnst$p_exit, cnst$p_enter)
  ))
  sim_states[h, ] <- shock_state
  factor_state <- sweep(factor_state, 2, ar, "*") |>
    sweep(2, intercept, "+")
  factor_state <- factor_state +
    matrix(
      rnorm(config$simulations$nsim * cnst$nfactor),
      ncol = cnst$nfactor
    ) %*%
      t(covariance_root)
  noise <- sweep(
    matrix(rnorm(config$simulations$nsim * nseries), ncol = nseries),
    2,
    idiosyncratic_sd,
    "*"
  )
  simulated_baseline <- sweep(
    factor_state %*% t(factor_loadings) + noise,
    2,
    series_scale,
    "*"
  ) |>
    sweep(2, series_center, "+")
  sim_baseline[h, ] <- rowSums(simulated_baseline)
  simulated_migration <- simulated_baseline +
    outer(as.numeric(shock_state), shock_excess)
  simulation_slice <- array(
    as.vector(t(simulated_migration)),
    dim = c(
      length(cnst$age_groups),
      length(cnst$sexes),
      config$simulations$nsim
    )
  )
  sim_netmigration[, h, , ] <- aperm(simulation_slice, c(1, 3, 2))
}
forecast_netmigration <- sim_netmigration |>
  array2DF() |>
  rename(netmigration = Value) |>
  mutate(
    h = as.integer(h),
    year = h + config$forecast$jumpoff,
    sim = as.integer(sim)
  ) |>
  relocate(year, h, age, sex, sim, netmigration)
stopifnot(
  !anyNA(forecast_netmigration),
  all(is.finite(forecast_netmigration$netmigration))
)

# Export ------------------------------------------------------------------

write_csv(forecast_netmigration, file = paths$output$forecast)
# Store the exact fit and state paths so diagnostics do not refit the model.
saveRDS(
  list(
    config = config,
    cnst = cnst,
    observed = netmigration,
    detection = detection,
    variance = factor_model$sdev^2 / sum(factor_model$sdev^2),
    loadings = factor_loadings,
    scores = baseline_scores,
    innovations = innovations,
    innovation_years = years[pair_end],
    ar = ar,
    intercept = intercept,
    residuals = residuals_normal,
    normal_years = years[normal],
    baseline_counts = baseline_counts,
    shock_excess = shock_excess,
    shock_magnitude = shock_magnitude,
    sim_states = sim_states,
    sim_baseline = sim_baseline
  ),
  paths$output$model
)
message("Detected shock years: ", paste(years[!normal], collapse = ", "))
message("Fixed annual shock excess: ", round(shock_magnitude), " migrants")
