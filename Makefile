R := Rscript --vanilla

.PHONY: all format

all: tmp/dependencies.done tmp/download.done

tmp/dependencies.done: src/_install_dependencies.R
	$(R) src/_install_dependencies.R
	touch $@

tmp/download.done: tmp/dependencies.done \
		src/mortality/download_finnish_mortality.R \
		src/population/download_finnish_population.R \
		src/fertility/download_finnish_asfrs.R \
		src/fertility/download_finnish_births.R \
		src/migration/download_finnish_netmigration.R
	$(R) src/mortality/download_finnish_mortality.R
	$(R) src/population/download_finnish_population.R
	$(R) src/fertility/download_finnish_asfrs.R
	$(R) src/fertility/download_finnish_births.R
	$(R) src/migration/download_finnish_netmigration.R
	touch $@

format:
	air format .
