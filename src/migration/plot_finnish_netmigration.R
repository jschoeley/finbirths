# Plot Finnish international net migration by age group and sex.
#
# Show annual net migration for every available age group, with separate lines
# for males and females.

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
  netmigration = "./dat/migration/finnish_netmigration_by_age_year_sex.csv",
  config.yaml = "./cfg/config.yaml",
  global_objects.R = "./src/_global_objects.R"
)
paths$output <- list(
  plot = "./out/migration-descriptive-netmigration-agegroup_sex.pdf"
)

# global configuration
config <- read_yaml(paths$input$config.yaml)

# global objects and functions
source(paths$input$global_objects.R)

# constants specific to this analysis
cnst <- within(list(), {
  age_groups <- c(
    paste(seq(0, 70, 5), seq(4, 74, 5), sep = " - "),
    "75 -"
  )
  age_labels <- c(age_groups[-length(age_groups)], "75+")
  sexes <- c("Male", "Female")
})

# Prepare net migration ---------------------------------------------------

netmigration <- read_csv(paths$input$netmigration, show_col_types = FALSE) |>
  filter(age %in% cnst$age_groups) |>
  mutate(
    age = factor(
      age,
      levels = cnst$age_groups,
      labels = cnst$age_labels
    ),
    sex = recode(sex, Males = "Male", Females = "Female"),
    sex = factor(sex, levels = cnst$sexes)
  )

stopifnot(
  !anyNA(netmigration),
  !anyDuplicated(netmigration[c("year", "age", "sex")]),
  all(table(netmigration$year, netmigration$sex) == length(cnst$age_groups))
)

# Plot --------------------------------------------------------------------

plot_netmigration <-
  ggplot(netmigration, aes(x = year, y = netmigration, colour = sex)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.4) +
  facet_wrap(~age, ncol = 4, labeller = label_both) +
  scale_colour_manual(values = unlist(config$figspec$colors$sex)) +
  labs(
    title = "Finnish international net migration",
    subtitle = "Age groups by sex",
    x = "Year",
    y = "Net migration",
    colour = "Sex",
    caption = "Source: Statistics Finland, table 11a7."
  ) +
  MyGGplotTheme() +
  theme(legend.position = "bottom")

# Export ------------------------------------------------------------------

ggsave(
  filename = paths$output$plot,
  plot = plot_netmigration,
  width = config$figspec$dimensions$width,
  height = 200,
  units = "mm"
)
