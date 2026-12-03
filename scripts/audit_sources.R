dir.create('data/raw',recursive=TRUE,showWarnings=FALSE)
dir.create('results',showWarnings=FALSE)
source('R/download.R')
requests <- list(
  sup=c('SUP','Q.GR.','supervisory_greece'),
  loans=c('BSI','M.GR.N.A.A20.A.1.U6.2240.Z01.E','nfc_loans'),
  rates=c('MIR','M.GR.B...R.A.2240.EUR.N','nfc_rates'),
  hicp=c('ICP','M.GR.N.000000.4.INX','hicp'),
  yield=c('IRS','M.GR.L.L40.CI.0000.EUR.N.Z','greek_yield'),
  bund=c('IRS','M.DE.L.L40.CI.0000.EUR.N.Z','german_yield'),
  euribor=c('FM','M.U2.EUR.RT.MM.EURIBOR3MD_.HSTA','euribor'))
out <- list()
for(n in names(requests)) {
  r <- requests[[n]]
  out[[n]] <- tryCatch({
    d <- ecb(r[1],r[2],r[3]); cols <- intersect(c('KEY','TITLE','TITLE_COMPL','UNIT','UNIT_MULT'),names(d))
    print(head(unique(d[,cols,drop=FALSE]),20))
    unique(d[,cols,drop=FALSE])
  },error=function(e) {cat(n,conditionMessage(e),'\n');NULL})
}
saveRDS(out,'results/ecb_series_inventory.rds')
fetch('https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/namq_10_gdp?lang=EN&geo=EL&na_item=B1GQ&sinceTimePeriod=2000-Q1','data/raw/gdp.json')
