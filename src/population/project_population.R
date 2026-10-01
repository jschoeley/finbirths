# Project Finnish population, deaths, and births for each stochastic path.
#
# Pair complete component paths reproducibly. Split grouped migration with
# fixed jump-off population weights, then apply annual two-sex Leslie matrices.
# Single ages 0-99 are followed by an open 100+ class (stored as age 100).

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(readr)

# Constants ---------------------------------------------------------------

setwd(".")
paths <- list()
paths$input <- list(
  population = "./dat/population/finnish_population_by_age_year_sex.csv",
  mortality = "./out/mortality-forecast-asdr-age_sex.csv",
  fertility = "./out/fertility-forecast-asfr-age.csv",
  migration = "./out/migration-forecast-netmigration-agegroup_sex.csv",
  config.yaml = "./cfg/config.yaml",
  projection_function = "./src/population/ProjectPopulation.R"
)
paths$output <- list(
  population = "./out/population-projection-population-age_sex.csv",
  deaths = "./out/mortality-projection-deaths-age_sex.csv",
  births = "./out/fertility-projection-births-maternal_age.csv",
  pairing = "./out/population-projection-draw_pairing-component.csv"
)
config <- read_yaml(paths$input$config.yaml)
source(paths$input$projection_function)
cnst <- within(list(), {
  ages <- 0:100
  maternal_ages <- 15:49
  migration_ages <- seq(0, 75, 5)
  sexes <- c("Males", "Females")
  h <- config$forecast$h
  nsim <- config$simulations$nsim
  jumpoff <- config$forecast$jumpoff
})
stopifnot(cnst$jumpoff + cnst$h == config$forecast$target)

# Prepare initial population and fixed migration weights ------------------

initial <- read_csv(paths$input$population, show_col_types = FALSE) |>
  filter(year == cnst$jumpoff)
stopifnot(
  !anyNA(initial),
  !anyDuplicated(initial[c("age", "sex")]),
  setequal(initial$sex, cnst$sexes),
  all(is.finite(initial$population)),
  all(initial$population >= 0)
)
initial <- initial |>
  mutate(age = pmin(age, max(cnst$ages))) |>
  group_by(age, sex) |>
  summarise(population = sum(population), .groups = "drop") |>
  arrange(match(sex, cnst$sexes), age)
stopifnot(
  nrow(initial) == length(cnst$ages) * length(cnst$sexes),
  setequal(initial$age, cnst$ages)
)
p0 <- matrix(initial$population, nrow = length(cnst$ages))
migration_group <- pmin(5 * (cnst$ages %/% 5), 75)
migration_index <- match(migration_group, cnst$migration_ages)
migration_weights <- p0
for (sex in seq_along(cnst$sexes)) {
  for (group in cnst$migration_ages) {
    index <- migration_group == group
    stopifnot(sum(p0[index, sex]) > 0)
    migration_weights[index, sex] <- p0[index, sex] / sum(p0[index, sex])
  }
}

# Read complete forecast grids into age x horizon x sex x simulation arrays.
ReadForecast <- function(path, measure, ages, sexes, grouped = FALSE) {
  data <- read_csv(path, show_col_types = FALSE)
  if (!"sex" %in% names(data)) {
    data$sex <- "Females"
  }
  if (grouped) {
    data$age <- parse_number(data$age)
  }
  stopifnot(
    !anyNA(data),
    all(is.finite(data[[measure]])),
    setequal(data$age, ages),
    setequal(data$sex, sexes),
    setequal(data$h, seq_len(cnst$h)),
    setequal(data$sim, seq_len(cnst$nsim)),
    nrow(data) == length(ages) * cnst$h * length(sexes) * cnst$nsim,
    !anyDuplicated(data[c("age", "h", "sex", "sim")])
  )
  if ("year" %in% names(data)) {
    stopifnot(all(data$year == cnst$jumpoff + data$h))
  }
  data <- data |> arrange(sim, match(sex, sexes), h, match(age, ages))
  array(data[[measure]], c(length(ages), cnst$h, length(sexes), cnst$nsim))
}
mortality <- ReadForecast(paths$input$mortality, "asdr", cnst$ages, cnst$sexes)
fertility <- ReadForecast(
  paths$input$fertility,
  "asfr",
  cnst$maternal_ages,
  "Females"
)
migration <- ReadForecast(
  paths$input$migration,
  "netmigration",
  cnst$migration_ages,
  cnst$sexes,
  grouped = TRUE
)
stopifnot(all(mortality >= 0), all(fertility >= 0))

# Pair paths without breaking within-component temporal or sex dependence.
set.seed(config$simulations$seed)
pairing <- tibble(
  sim = seq_len(cnst$nsim),
  mortality_sim = sample.int(cnst$nsim),
  fertility_sim = sample.int(cnst$nsim),
  migration_sim = sample.int(cnst$nsim)
)

# Project every paired path -----------------------------------------------

population <- deaths <- array(
  NA_real_,
  c(length(cnst$ages), cnst$h, length(cnst$sexes), cnst$nsim),
  dimnames = list(
    age = cnst$ages,
    h = seq_len(cnst$h),
    sex = cnst$sexes,
    sim = seq_len(cnst$nsim)
  )
)
births <- array(
  NA_real_,
  c(length(cnst$maternal_ages), cnst$h, cnst$nsim),
  dimnames = list(
    maternal_age = cnst$maternal_ages,
    h = seq_len(cnst$h),
    sim = seq_len(cnst$nsim)
  )
)
for (sim in seq_len(cnst$nsim)) {
  m <- pairing$mortality_sim[sim]
  f <- pairing$fertility_sim[sim]
  n <- pairing$migration_sim[sim]
  f_xtf <- matrix(0, length(cnst$ages), cnst$h)
  f_xtf[match(cnst$maternal_ages, cnst$ages), ] <- fertility[,, 1, f]
  n_xtm <- migration[migration_index, , 1, n] * migration_weights[, 1]
  n_xtf <- migration[migration_index, , 2, n] * migration_weights[, 2]
  # Preserve the supplied group totals, including negative net migration.
  for (group in seq_along(cnst$migration_ages)) {
    index <- migration_index == group
    stopifnot(
      max(abs(
        colSums(n_xtm[index, , drop = FALSE]) - migration[group, , 1, n]
      )) <
        1e-8,
      max(abs(
        colSums(n_xtf[index, , drop = FALSE]) - migration[group, , 2, n]
      )) <
        1e-8
    )
  }
  projected <- tryCatch(
    ProjectPopulation(
      p0[, 1],
      p0[, 2],
      mortality[,, 1, m],
      mortality[,, 2, m],
      f_xtf,
      n_xtm,
      n_xtf,
      H = cnst$h,
      srb = config$projection$srb,
      jumpoff = cnst$jumpoff
    ),
    error = function(e) {
      stop(
        sprintf(
          "Projection sim=%d (mortality=%d, fertility=%d, migration=%d): %s",
          sim,
          m,
          f,
          n,
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
  population[,,, sim] <- projected$population[, -1, ]
  deaths[,,, sim] <- projected$deaths
  births[,, sim] <- projected$births[match(cnst$maternal_ages, cnst$ages), ]
}

# Export ------------------------------------------------------------------

# Export only after every path succeeds; do not silently cap migration.
ExportProjection <- function(draws, measure, path) {
  stopifnot(all(is.finite(draws)), all(draws >= 0))
  data <- array2DF(draws)
  names(data)[names(data) == "Value"] <- measure
  data <- data |>
    mutate(h = as.integer(h), year = cnst$jumpoff + h, sim = as.integer(sim))
  if ("age" %in% names(data)) {
    data$age <- as.integer(data$age)
  }
  if ("maternal_age" %in% names(data)) {
    data$maternal_age <- as.integer(data$maternal_age)
  }
  data <- data |> relocate(year, h, sim)
  write_csv(data, path)
}
ExportProjection(population, "population", paths$output$population)
ExportProjection(deaths, "deaths", paths$output$deaths)
ExportProjection(births, "births", paths$output$births)
write_csv(pairing, paths$output$pairing)
