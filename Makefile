R := Rscript --vanilla

.PHONY: all format

all: tmp/dependencies.done tmp/download.done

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

tmp/fertility-forecast.done: tmp/download.done tmp/dependencies.done
	$(R) src/fertility/forecast_asfrs_PPS.R
	$(R) src/fertility/forecast_regioncomposition_of_births.R
	$(R) src/fertility/plot_regioncomposition_of_births.R
	$(R) src/fertility/plot_forecast_regioncomposition_of_births.R

format:
	air format .
