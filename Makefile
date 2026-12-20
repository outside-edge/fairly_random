RSCRIPT = Rscript

.PHONY: restore lock-check audit revised exhibits manuscript analysis test check models ci-docker

analysis: exhibits audit

restore:
	$(RSCRIPT) -e 'renv::restore(prompt = FALSE)'

lock-check:
	$(RSCRIPT) -e 'stopifnot(renv::status()$$synchronized)'

audit: revised
	$(RSCRIPT) scripts/01_audit.R

revised:
	mkdir -p tabs
	$(RSCRIPT) scripts/01_recode.R
	$(RSCRIPT) scripts/02_results_revised.R

test: audit
	$(RSCRIPT) tests/revised.R
	$(RSCRIPT) tests/audit.R
	$(RSCRIPT) tests/replication.R

check: lock-check paper lint test

models:
	$(RSCRIPT) scripts/02_audit_models.R

ci-docker:
	docker run --rm -v "$(CURDIR):/project" -w /project rocker/r-ver:4.6.0 make test RSCRIPT="Rscript --vanilla"

.PHONY: lint benchmark
lint:
	$(RSCRIPT) -e 'files <- c(Sys.glob("R/*.R"), Sys.glob("scripts/*revised.R"), "scripts/00_import_tosses.R", "scripts/00_source_evidence.R", "scripts/01_recode.R", Sys.glob("scripts/*audit*.R"), "scripts/03_check_cricsheet.R", "scripts/05_compare_sources.R", Sys.glob("tests/*.R")); issues <- do.call(c, lapply(files, lintr::lint)); print(issues); stopifnot(!length(issues))'

benchmark:
	$(RSCRIPT) scripts/03_check_cricsheet.R "$(ODIS)"

.PHONY: replication
replication:
	$(RSCRIPT) scripts/04_replication_by_gaurav_dplyr.R
	$(RSCRIPT) tests/replication.R

.PHONY: paper sources
exhibits: revised
	$(RSCRIPT) scripts/04_missing_audit.R
	$(RSCRIPT) scripts/03_paper_revised.R
	$(RSCRIPT) tests/exhibits.R

paper: exhibits
	$(MAKE) manuscript

manuscript:
	cd ms && latexmk -pdf -interaction=nonstopmode -halt-on-error -outdir=build ms.tex
	cp ms/build/ms.pdf ms/cricket_paper.pdf

sources:
	$(RSCRIPT) scripts/05_compare_sources.R
