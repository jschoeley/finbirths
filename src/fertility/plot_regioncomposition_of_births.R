# Plot the regional composition of Finnish births over time.
#
# Centered log-ratios compare each region's annual birth share with the
# geometric mean share across regions: log(share) - mean(log(share)).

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
  births = "./dat/fertility/fertility-download-births-year_region.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/fertility-descriptive-birth_share-region.pdf"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  regions <- c(
    MK01 = "Uusimaa",
    MK02 = "Southwest Finland",
    MK04 = "Satakunta",
    MK05 = "Kanta-Häme",
    MK06 = "Pirkanmaa",
    MK07 = "Päijät-Häme",
    MK08 = "Kymenlaakso",
    MK09 = "South Karelia",
    MK10 = "South Savo",
    MK11 = "North Savo",
    MK12 = "North Karelia",
    MK13 = "Central Finland",
    MK14 = "South Ostrobothnia",
    MK15 = "Ostrobothnia",
    MK16 = "Central Ostrobothnia",
    MK17 = "North Ostrobothnia",
    MK18 = "Kainuu",
    MK19 = "Lapland",
    MK21 = "Åland"
  )
})

# Transform annual birth shares -------------------------------------------

births <- read_csv(paths$input$births)

# Log-ratios require positive, observed counts and a complete composition.
stopifnot(
  !anyNA(births),
  all(births$births > 0),
  !anyDuplicated(births[c("year", "region")]),
  setequal(births$region, names(cnst$regions)),
  all(table(births$year) == length(cnst$regions))
)

regioncomposition <- births |>
  group_by(year) |>
  mutate(
    share = births / sum(births),
    logratio = log(share) - mean(log(share))
  ) |>
  ungroup() |>
  mutate(
    region = factor(region, levels = names(cnst$regions), labels = cnst$regions)
  )

# Plot --------------------------------------------------------------------

plot_regioncomposition <-
  ggplot(regioncomposition, aes(x = year, y = logratio)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~region, ncol = 4) +
  labs(
    title = "Regional composition of Finnish births",
    subtitle = "Centered log-ratios of annual birth shares",
    x = "Year",
    y = "Log(share / geometric mean share)",
    caption = "Source: Statistics Finland, table 12dy. Regional boundaries: 1 January 2026."
  ) +
  MyGGplotTheme()

# Export ------------------------------------------------------------------

ggsave(
  filename = paths$output$plot,
  plot = plot_regioncomposition,
  width = config$figspec$dimensions$width,
  height = 220,
  units = "mm"
)
