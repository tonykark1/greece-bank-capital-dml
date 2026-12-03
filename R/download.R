fetch <- function(url,file) {
  if(file.exists(file)) return(invisible(file))
  cat('Downloading',url,'\n')
  download.file(url,file,mode='wb',quiet=TRUE,method='libcurl')
  invisible(file)
}
ecb <- function(flow,key,name) {
  file <- paste0('data/raw/',name,'.csv')
  fetch(paste0('https://data-api.ecb.europa.eu/service/data/',flow,'/',key,
               '?format=csvdata&startPeriod=2000-01-01'),file)
  read.csv(file,check.names=FALSE,stringsAsFactors=FALSE)
}
