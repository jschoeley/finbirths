#' Cohort Component Population Projection
#'
#' Ages are single years with the last row an open age class. Rates apply to
#' beginning-year stocks; newborns have half-year exposure. Migration
#' enters at year-end. Deaths use beginning-year age, plus newborn deaths at 0.
#'
#' @param p0_xm Vector of initial male population by age.
#' @param p0_xf Vector of initial female population by age.
#' @param M_xtm Matrix of male mortality rates by age x forecast step.
#' @param M_xtf Matrix of female mortality rates by age x forecast step.
#' @param F_xtf Matrix of fertility rates by age x forecast step.
#' @param N_xtm Matrix of male net-migration by age x forecast step.
#' @param N_xtf Matrix of female net-migration by age x forecast step.
#' @param H Scalar number of projection steps >= 1.
#' @param srb Scalar sex ratio at birth.
#' @param jumpoff Jump-off year (for label only).
#'
#' @returns
#' A list with age x forecast step x sex arrays of population and deaths, and an
#' age x forecast step matrix of births.
#'
#' @examples
#' mortality <- c(0.0001, 0.001, 0.01, 0.1, 1)
#' mortality <- cbind(mortality, 0.5*mortality)
#' fertility <- cbind(c(0, 0.5, 0.4, 0, 0), c(0, 0.4, 0.3, 0, 0))
#' netmigration <- cbind(c(0, 5, 10, -2, 0), c(0, 3, 8, 4, 1))
#'
#' projection <- ProjectPopulation(
#'   p0_xm = c(100, 90, 80, 70, 60),
#'   p0_xf = c(100, 95, 85, 75, 65),
#'   M_xtm = mortality,
#'   M_xtf = 0.95*mortality,
#'   F_xtf = fertility,
#'   N_xtm = netmigration,
#'   N_xtf = 0.8*netmigration
#' )
#' projection
ProjectPopulation <- function(
  p0_xm,
  p0_xf,
  M_xtm,
  M_xtf,
  F_xtf,
  N_xtm,
  N_xtf,
  H = ncol(F_xtf),
  srb = 1.04,
  jumpoff = 0
) {

  # CHECK INPUT
  nage <- length(p0_xm)
  stopifnot(
    nage >= 2,
    length(p0_xf) == nage,
    H >= 1,
    H == as.integer(H),
    is.finite(srb),
    srb > 0,
    all(is.finite(c(p0_xm, p0_xf))),
    all(c(p0_xm, p0_xf) >= 0)
  )
  for (schedule in list(M_xtm, M_xtf, F_xtf, N_xtm, N_xtf)) {
    stopifnot(
      is.matrix(schedule),
      all(dim(schedule) == c(nage, H)),
      all(is.finite(schedule))
    )
  }
  stopifnot(all(M_xtm >= 0), all(M_xtf >= 0), all(F_xtf >= 0))

  # PREPARE RESULT ARRAYS
  population <- array(
    0,
    c(nage, H + 1, 2), # jump-off population plus projection
    dimnames = list(age = 0:(nage - 1), h = 0:H, sex = c("Males", "Females"))
  )
  population[, 1, 1] <- p0_xm
  population[, 1, 2] <- p0_xf

  deaths <- array(
    0,
    c(nage, H, 2),
    dimnames = list(
      age = 0:(nage - 1),
      # no deaths at jump-off, first deaths during first year of projection
      h = 1:H,
      sex = c("Males", "Females")
    )
  )
  births <- matrix(
    0,
    nage,
    H,
    dimnames = list(
      maternal_age = 0:(nage - 1),
      # no births at jump-off, first births during first year of projection
      h = 1:H
    )
  )
  birth_share <- c(srb, 1) / (1 + srb) # (p_male, p_female)

  # PERFORM PROJECTION
  # this indexes the subdiagonal of the Leslie matrix
  subdiag <- cbind(2:nage, 1:(nage - 1))
  for (h in 1:H) {
    start <- population[, h, ]
    # age x sex matrices of mortality and migration
    mortality <- cbind(M_xtm[, h], M_xtf[, h])
    migration <- cbind(N_xtm[, h], N_xtf[, h])
    # derive survival from assumption of constant hazards over single year
    survival <- exp(-mortality)
    # half a year exposure for newborns as we assume them to be born
    # mid interval on average
    newborn_survival <- exp(-mortality[1, ] / 2)
    # births by sex from female population, fertility rates, and srb
    births[, h] <- start[, 2] * F_xtf[, h]
    births_sex <- sum(births[, h]) * birth_share

    for (sex in 1:2) { # 1: male, 2: female
      # create Leslie matrix
      leslie <- matrix(0, nage, nage)
      leslie[subdiag] <- survival[-nage, sex]
      leslie[nage, nage] <- survival[nage, sex]
      if (sex == 2) { # Leslie matrix for women accounts for female births
        leslie[1, ] <- F_xtf[, h] * birth_share[2] * newborn_survival[2]
      }
      # perform projection
      population[, h + 1, sex] <-
        as.vector(leslie %*% start[, sex]) + migration[, sex]
      if (sex == 1) { # male births are added postprojection
        population[1, h + 1, 1] <-
          population[1, h + 1, 1] + births_sex[1] * newborn_survival[1]
      }
    }
    # derive deaths
    deaths[, h, ] <- start * (-expm1(-mortality)) # 1-p=-(e^(-mu)-1)
    deaths[1, h, ] <-
      deaths[1, h, ] + births_sex * (-expm1(-mortality[1, ] / 2))

    # TEST PROJECTION

    # test for negative population (could happen due to net-migration)
    invalid <- which(population[, h + 1, ] < 0, arr.ind = TRUE)
    if (nrow(invalid) > 0) {
      age <- invalid[1, 1] - 1
      sex <- invalid[1, 2]
      stop(
        sprintf(
          "Negative population at year=%d (h=%d), age=%s, sex=%s: %.6f (net migration %.6f)",
          jumpoff + h,
          h,
          if (age == nage - 1) paste0(age, "+") else age,
          dimnames(population)$sex[sex],
          population[age + 1, h + 1, sex],
          migration[age + 1, sex]
        ),
        call. = FALSE
      )
    }
    # test for total change being consistent with natural change + net migration
    balance <-
      colSums(start) +
      births_sex -
      colSums(deaths[, h, ]) +
      colSums(migration)
    stopifnot(
      all(is.finite(population[, h + 1, ])),
      all(
        abs(colSums(population[, h + 1, ]) - balance) <
          1e-8 * pmax(1, abs(balance))
      )
    )
  }

  # ASSEMBLE RESULT
  result <- list(
    population = population,
    deaths = deaths,
    births = births
  )

  return(result)

}
