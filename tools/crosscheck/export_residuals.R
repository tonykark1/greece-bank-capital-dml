# Exports the cross-fitted residuals behind the main GDP estimates (horizons 0-3) for the statsmodels check.
# Run from the repository root: Rscript --vanilla tools/crosscheck/export_residuals.R
fits <- readRDS("results/empirical_fits.rds")
rows <- lapply(0:3, function(h) {
  f <- fits[[paste0("gdp__", h, "__main_rcf_gold")]]
  data.frame(horizon = h, q = f$q, u = f$u, v = f$v)
})
dir.create("tools/crosscheck/tmp", showWarnings = FALSE)
write.csv(do.call(rbind, rows), "tools/crosscheck/tmp/residuals.csv", row.names = FALSE)
