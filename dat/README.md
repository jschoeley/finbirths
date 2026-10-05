# Source data

```r
source("src/mortality/download_finnish_mortality.R")
source("src/population/download_finnish_population.R")
source("src/fertility/download_birthrates_by_year_agegroup.R")
source("src/fertility/download_births_by_year_region.R")
source("src/migration/download_finnish_netmigration.R")
```

## Sources and coverage

All scripts request all available years. The coverage below describes the tables
at implementation; later releases may extend the time series or revise values.

| Dataset | StatFin table (API metadata) | Current years | Age coverage | Unit |
|---|---|---|---|---|
| Deaths | [12ag](https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/kuol/12ag.px) | 1980–2025 | Single years, 0–112 | Deaths |
| Population | [11rd](https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/vaerak/11rd.px) | 1972–2025 | Single years, 0–112 | Persons on 31 December |
| Age-specific fertility rates (ASFRs) | [12ds](https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/synt/12ds.px) | 1990–2025 | Five-year maternal age groups, 15–49 | Live births per 1,000 women of the mean population in each age group |
| Regional births | [12dy](https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/synt/12dy.px) | 1990–2025 | All maternal ages | Live births |
| International net migration | [11a7](https://pxdata.stat.fi/PxWeb/api/v1/en/StatFin/muutl/11a7.px) | 1990–2025 | Five-year groups, 0–74, plus 75+ | Immigration minus emigration |

## Files and columns

Paths below are relative to `dat/`.

| File | Columns |
|---|---|
| `mortality/finnish_deaths_by_age_sex_year.csv` | `year`, `age`, `sex`, `deaths` |
| `population/finnish_population_by_age_year_sex.csv` | `year`, `age`, `sex`, `population` |
| `fertility/fertility-download-birthrates-year_age.csv` | `year`, `age`, `asfr` |
| `fertility/fertility-download-births-year_region.csv` | `year`, `region`, `births` |
| `migration/finnish_netmigration_by_age_year_sex.csv` | `year`, `age`, `sex`, `netmigration` |

- Except for regional births, all series refer to the whole country.
- Sex labels are `Males` and `Females`; combined-sex totals are not included.
- Deaths and population use integer ages. Population age is age at 31 December.
- ASFR and migration age groups retain the source labels, such as `15 - 19`.
  Migration's `75 -` means 75 years and older, not age 75 alone. No single-age
  migration estimates are produced.
- ASFRs remain per 1,000 women. The existing forecast script converts them to
  rates per woman; the input filename and schema are unchanged.
- Missing source values remain missing, not zero. Negative net migration is valid.

## Regional births: fixed maakunta boundaries

Table 12dy applies the regional division of **1 January 2026 to the whole time
series**, with merged municipalities combined. The script requests Statistics
Finland's server-side aggregation `agg:_Regions 2026.agg`, rather than combining
municipalities locally. It selects the 19 maakunta codes (`MK01`, `MK02`,
`MK04`–`MK19`, `MK21`), including Åland and excluding national/mainland totals.

`region` stores the official `MK` code. Codes are retained because `pxweb` 0.17.0
cannot resolve aggregated region labels from this table's municipality-only base
metadata. The regional classification is deliberately fixed in the query; review
the area variable and aggregation identifier when adopting a newer boundary vintage.

## Regional map boundaries

`population/finnish_regions_2026.geojson` contains the 19 maakunta boundaries,
including Åland, from Statistics Finland's WFS layer
`tilastointialueet:maakunta1000k_2026` at 1:1,000,000 scale. The plotting script
caches this file on first use. These 2026 boundaries match the regional division
used for births. The `maakunta` codes are prefixed with `MK` to join birth data.

Source: https://geo.stat.fi/geoserver/tilastointialueet/wfs?service=WFS&version=2.0.0&request=GetFeature&typeName=tilastointialueet:maakunta1000k_2026&outputFormat=json

## World Population Prospects benchmark

`src/population/download_wpp_projections.R` acquires Finland's demographic
indicators from **UN World Population Prospects 2024, medium variant** (LocID
246). It retains the source columns in
`population/wpp2024_demographic_indicators_medium_finland.csv`, covering the
configured jump-off year through one year beyond the forecast target. The
adjacent `.yaml` records the URL, download time, release, units, and timing.

`TPopulation1Jan`, `Births`, `Deaths`, and `NetMigrations` are in thousands.
The comparison script converts them to persons/events. End-of-year population
in year y is compared with WPP's 1 January population in y+1; components are
compared in calendar year y. The extra target+1 row supplies the final stock.
Baseline-change plots subtract each source's own jump-off baseline. Our baseline
uses observed StatFin population, regional births summed nationally, deaths,
and net migration. WPP medium is a scenario trajectory, not an uncertainty
bound or observed truth. Falling inside our interval measures agreement, not
predictive accuracy.

Source: https://population.un.org/wpp/assets/Excel%20Files/1_Indicator%20(Standard)/CSV_FILES/WPP2024_Demographic_Indicators_Medium.csv.gz

## Validation

All five scripts were run against the live API using `pxweb` 0.17.0. Outputs had
unique demographic keys and no missing values. Deaths, population, regional births,
and net migration summed to the published national totals in every available year.
Net migration also equalled immigration minus emigration in every age/year/sex cell.
The existing ASFR forecast input schema and seven 2025 jump-off rates were verified.
