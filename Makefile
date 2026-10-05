R := Rscript

.PHONY: all format

all: tmp/dependencies.done \
	 tmp/download.done \
	 tmp/mortality-forecast.done \
	 tmp/fertility-forecast.done \
	 tmp/migration-forecast.done \
	 tmp/population-projection.done

tmp/dependencies.done: src/_install_dependencies.R
	$(R) src/_install_dependencies.R
	touch $@

tmp/download.done: tmp/dependencies.done
	$(R) src/mortality/download_finnish_mortality.R
	$(R) src/population/download_finnish_population.R
	$(R) src/fertility/download_finnish_asfrs.R
	$(R) src/fertility/download_finnish_births.R
	$(R) src/migration/download_finnish_netmigration.R
	touch $@

tmp/migration-forecast.done: tmp/download.done cfg/config.yaml
	$(R) src/migration/forecast_netmigration_markov.R
	$(R) src/migration/plot_finnish_netmigration.R
	$(R) src/migration/plot_forecast_netmigration.R
	$(R) src/migration/plot_diagnostics_forecast_netmigration.R
	touch $@

tmp/mortality-forecast.done: tmp/download.done cfg/config.yaml
	$(R) src/mortality/forecast_asdr_LC.R
	$(R) src/mortality/plot_forecast_asdr.R
	touch $@

tmp/fertility-forecast.done: tmp/download.done cfg/config.yaml
	$(R) src/fertility/forecast_asfrs_PPS.R
	$(R) src/fertility/split_forecast_asfrs.R
	$(R) src/fertility/forecast_regioncomposition_of_births.R
	$(R) src/fertility/plot_regioncomposition_of_births.R
	$(R) src/fertility/plot_forecast_regioncomposition_of_births.R
	touch $@

tmp/population-projection.done: tmp/fertility-forecast.done \
	tmp/mortality-forecast.done \
	tmp/migration-forecast.done \
	cfg/config.yaml
	$(R) src/population/project_population.R
	$(R) src/population/redistribute_births_across_regions.R
	$(R) src/population/plot_national_population_projections.R
	$(R) src/population/plot_regional_population_projections.R
	touch $@

format:
	air format .
