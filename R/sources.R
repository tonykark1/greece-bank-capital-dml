source_registry <- function() {
  keys <- list(supervisory_items=c('SUP','Q.GR.W0._Z.._T.SII._Z._Z._Z..C'),
    supervisory_levels=c('SUP','Q.GR.W0._Z.._T.SII._Z.ALL.LE.E.C'),
    nfc_loans=c('BSI','M.GR.N.A.A20.A.1.U6.2240.Z01.E'),
    loan_measures=c('BSI','M.GR.N.A.A20.A..U6.2240.Z01.E'),
    nfc_rates=c('MIR','M.GR.B...R.A.2240.EUR.N'),
    hicp=c('ICP','M.GR.N.000000.4.INX'),
    greek_yield=c('IRS','M.GR.L.L40.CI.0000.EUR.N.Z'),
    german_yield=c('IRS','M.DE.L.L40.CI.0000.EUR.N.Z'),
    euribor=c('FM','M.U2.EUR.RT.MM.EURIBOR3MD_.HSTA'))
  out <- data.frame(file=paste0('data/raw/',names(keys),'.csv'),
    url=vapply(keys,function(k)paste0('https://data-api.ecb.europa.eu/service/data/',k[1],'/',k[2],
      '?format=csvdata&startPeriod=2000-01-01'),character(1)),stringsAsFactors=FALSE)
  rbind(out,data.frame(file='data/raw/gdp.json',url=paste0('https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/',
    'namq_10_gdp?lang=EN&geo=EL&na_item=B1GQ&sinceTimePeriod=2000-Q1')))
}
ensure_sources <- function() {
  registry <- source_registry(); frozen <- 'data/raw_manifest.csv'
  has_manifest <- file.exists(frozen)
  old <- if(has_manifest)read.csv(frozen)else NULL
  for(i in seq_len(nrow(registry))) {
    path <- registry$file[i]
    if(!file.exists(path) || file.info(path)$size==0) {
      # Download to a temporary file; a failed request cannot become a valid cache.
      temp <- paste0(path,'.partial'); on.exit(unlink(temp),add=TRUE)
      download.file(registry$url[i],temp,mode='wb',method='libcurl',quiet=TRUE)
      stopifnot(file.info(temp)$size>0)
      stopifnot(file.rename(temp,path))
    }
  }
  registry$md5 <- unname(tools::md5sum(registry$file))
  registry$bytes <- file.info(registry$file)$size
  registry$retrieved_date <- '2026-09-14'
  if(has_manifest) {
    expected <- old$md5[match(registry$file,old$file)]
    if(anyNA(expected)||any(expected!=registry$md5)) stop('Raw data differ from the frozen vintage. Restore the supplied raw files; do not silently refresh.')
  } else write.csv(registry,frozen,row.names=FALSE)
  registry
}
save_provenance <- function(registry) {
  paths <- unique(c(registry$file,list.files('R',full.names=TRUE),list.files('scripts',full.names=TRUE),
    list.files('tests',full.names=TRUE),'SPECIFICATION.md','SPECIFICATION_AMENDMENT.md','DESCRIPTION','README.md','renv.lock'))
  paths <- paths[file.exists(paths)]
  write.csv(data.frame(file=paths,md5=unname(tools::md5sum(paths))),
    'results/input_fingerprints.csv',row.names=FALSE)
  writeLines(capture.output(sessionInfo()),'results/sessionInfo.txt')
}
