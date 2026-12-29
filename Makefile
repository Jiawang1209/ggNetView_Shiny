R ?= /usr/local/bin/R
RSCRIPT ?= /usr/local/bin/Rscript
OUT ?= ../ggNetView-Shiny-0.5.0.zip

.PHONY: shiny-startup shiny-smoke shiny-manual-smoke shiny-browser-smoke shiny-builder-smoke shiny-analysis-smoke shiny-smoke-all shiny-layouts shiny-build shiny-test-helpers shiny-run package-build

shiny-startup:
	$(RSCRIPT) --vanilla tests/run_shiny_app_startup.R

shiny-smoke:
	$(RSCRIPT) --vanilla tests/run_shiny_core_workflow_smoke.R

shiny-manual-smoke:
	$(RSCRIPT) --vanilla tests/run_shiny_manual_workflow_smoke.R

shiny-browser-smoke:
	$(RSCRIPT) --vanilla tests/run_workbench_browser.R

shiny-layouts:
	$(RSCRIPT) --vanilla tests/run_workbench_layouts.R

shiny-builder-smoke:
	$(RSCRIPT) --vanilla tests/run_workbench_tests.R '^workbench-(builders|replay)'

shiny-analysis-smoke:
	$(RSCRIPT) --vanilla tests/run_workbench_tests.R '^workbench-(metrics|compare)'

shiny-test-helpers:
	$(RSCRIPT) --vanilla tests/run_workbench_tests.R

shiny-smoke-all: shiny-startup shiny-smoke shiny-manual-smoke shiny-test-helpers shiny-layouts shiny-browser-smoke

shiny-build:
	$(RSCRIPT) --vanilla tools/package_workbench.R "$(OUT)"

# Only for maintaining the legacy R package sources in this checkout.
package-build:
	$(R) CMD build . --no-build-vignettes --no-manual

shiny-run:
	$(RSCRIPT) --vanilla -e 'shiny::runApp("inst/app", launch.browser = TRUE)'
