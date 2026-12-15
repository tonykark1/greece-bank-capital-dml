# Line coverage of the estimation modules by tests/test_core.R. Run from the repository root:
#   Rscript tools/coverage.R
# Uses the committed raw data (no download) and writes the rounded percentage to coverage-pct.txt.
for (f in c("sources", "data")) source(file.path("R", paste0(f, ".R")))
registry <- ensure_sources()
d <- build_data()
src <- file.path("R", paste0(c("data", "dml", "simulation", "diagnostics"), ".R"))
cov <- covr::file_coverage(src, "tests/test_core.R", parent_env = globalenv())
pct <- covr::percent_coverage(cov)
cat(sprintf("Coverage: %.1f%%\n", pct))
writeLines(as.character(round(pct)), "coverage-pct.txt")
