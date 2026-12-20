RSCRIPT = Rscript

.PHONY: restore lock-check audit revised exhibits manuscript analysis test check models ci-docker

analysis: exhibits audit

# Keep the five stages in order even when make inherits parallel flags.
.NOTPARALLEL:

restore:
	$(RSCRIPT) -e 'renv::restore(prompt = FALSE)'

lock-check:
	$(RSCRIPT) -e 'stopifnot(renv::status()$$synchronized)'

audit: revised
	$(RSCRIPT) scripts/05_audit.R

revised:
	$(RSCRIPT) scripts/01_recode.R
	$(RSCRIPT) scripts/02_estimate.R

test: audit
	$(RSCRIPT) tests/workflow.R
	$(RSCRIPT) tests/revised.R
	$(RSCRIPT) tests/audit.R
	$(RSCRIPT) tests/replication.R

check: lock-check paper lint test

models:
	$(RSCRIPT) scripts/checks/audit_models.R

ci-docker:
	docker run --rm -v "$(CURDIR):/project" -w /project rocker/r-ver:4.6.0 make test RSCRIPT="Rscript --vanilla"

.PHONY: lint benchmark
lint:
	$(RSCRIPT) -e 'files <- Sys.glob(c("R/*.R", "scripts/*.R", "scripts/checks/*.R", "scripts/sources/*.R", "tests/*.R")); issues <- do.call(c, lapply(files, lintr::lint)); print(issues); stopifnot(!length(issues))'

benchmark:
	$(RSCRIPT) scripts/checks/check_cricsheet.R "$(ODIS)"

.PHONY: replication
replication:
	$(RSCRIPT) scripts/checks/replication.R
	$(RSCRIPT) tests/replication.R

.PHONY: paper sources
exhibits: revised
	$(RSCRIPT) scripts/03_missing.R
	$(RSCRIPT) scripts/04_exhibits.R
	$(RSCRIPT) tests/exhibits.R

paper: exhibits
	$(MAKE) manuscript

manuscript:
	cd ms && latexmk -pdf -interaction=nonstopmode -halt-on-error -outdir=build ms.tex
	cp ms/build/ms.pdf ms/cricket_paper.pdf

sources:
	$(RSCRIPT) scripts/checks/compare_sources.R
