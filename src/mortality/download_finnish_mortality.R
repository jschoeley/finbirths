# Download Finnish Deaths by Age, Year, Sex

# Init --------------------------------------------------------------------

library(yaml)
library(dplyr)
library(pxweb)
library(readr)

# Constants ---------------------------------------------------------------

# input and output paths
setwd(".")
paths <- list()
paths$input <- list(
  statfinurl = paste0(
    "https://statfin.stat.fi/PXWeb/api/v1/en/",
    "StatFin/kuol/12ag.px"
  )
)
paths$output <- list(
  finnish_deaths_by_age_year_sex.csv =
    "./dat/mortality/finnish_deaths_by_age_sex_year.csv"
)

# constants specific to this analysis
cnst <- within(list(), {})

# Download data -----------------------------------------------------------

# PXWEB query
pxweb_query_list <-
  list("timeperiod_y"=c("1980","1981","1982","1983","1984","1985","1986","1987","1988","1989","1990","1991","1992","1993","1994","1995","1996","1997","1998","1999","2000","2001","2002","2003","2004","2005","2006","2007","2008","2009","2010","2011","2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022","2023","2024","2025"),
       "sukupuoli_9_20180101"=c("1","2"),
       "ikaryhma_10_20180101"=c("000","001","002","003","004","005","006","007","008","009","010","011","012","013","014","015","016","017","018","019","020","021","022","023","024","025","026","027","028","029","030","031","032","033","034","035","036","037","038","039","040","041","042","043","044","045","046","047","048","049","050","051","052","053","054","055","056","057","058","059","060","061","062","063","064","065","066","067","068","069","070","071","072","073","074","075","076","077","078","079","080","081","082","083","084","085","086","087","088","089","090","091","092","093","094","095","096","097","098","099","100","101","102","103","104","105","106","107","108","109","110","111","112"),
       "contentscode"=c("kuol-vm11"))

# Download data
px_data <-
  pxweb_get(url = paths$input$statfinurl,
            query = pxweb_query_list)

# Convert to data.frame
finnish_deaths_by_age_year_sex <-
  as.data.frame(
    px_data,
    column.name.type = "text",
    variable.value.type = "text"
  ) |>
  transmute(
    year = as.integer(Year),
    age  = `Age`,
    sex = `Sex`,
    deaths = as.numeric(`Deaths`)
  )

# Export ------------------------------------------------------------------

# export results of analysis
write_csv(finnish_deaths_by_age_year_sex,
          file = paths$output$finnish_deaths_by_age_year_sex.csv)
