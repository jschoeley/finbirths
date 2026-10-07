R := Rscript

.PHONY: all format

all: tmp/dependencies.done \
	 tmp/download.done \
	 tmp/mortality-forecast.done \
	 tmp/fertility-forecast.done \
	 tmp/migration-forecast.done \
	 tmp/population-projection.done \
	 tmp/wpp-benchmark.done

tmp/dependencies.done: src/_install_dependencies.R
	$(R) src/_install_dependencies.R
	touch $@

tmp/download.done: tmp/dependencies.done
	$(R) src/mortality/download_finnish_mortality.R
	$(R) src/population/download_finnish_population.R
	$(R) src/fertility/download_birthrates_by_year_agegroup.R
	$(R) src/fertility/download_births_by_year_region.R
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

tmp/fertility-forecast.done: tmp/download.done cfg/config.yaml \
	src/fertility/analyse_birthrates_by_year_agegroup.Rmd \
	src/_global_objects.R
	$(R) src/fertility/forecast_birthrates_by_year_agegroup.R
	$(R) src/fertility/plot_forecast_birthrates_by_year_agegroup.R
	$(R) src/fertility/split_forecast_birthrates_to_single_age.R
	$(R) src/fertility/forecast_birthshares_by_year_region.R
	$(R) src/fertility/plot_observed_birthshares_by_year_region.R
	$(R) src/fertility/plot_forecast_birthshares_by_year_region.R
	$(R) -e 'rmarkdown::render("src/fertility/analyse_birthrates_by_year_agegroup.Rmd", output_file = "fertility-diagnostic-birthrates-year_agegroup.pdf", output_dir = "out", knit_root_dir = getwd(), intermediates_dir = "tmp")'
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

tmp/wpp-download.done: tmp/dependencies.done cfg/config.yaml \
	src/population/download_wpp_projections.R
	$(R) src/population/download_wpp_projections.R
	touch $@

tmp/wpp-benchmark.done: tmp/population-projection.done tmp/wpp-download.done \
	cfg/config.yaml src/_global_objects.R src/population/plot_projections_vs_wpp.R
	$(R) src/population/plot_projections_vs_wpp.R
	touch $@

format:
	air format .
