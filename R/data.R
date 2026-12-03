quarter_id <- function(x) {
  yr <- as.integer(substr(x,1,4))
  q <- ifelse(grepl('Q',x),as.integer(sub('.*Q','',x)),ceiling(as.integer(substr(x,6,7))/3))
  4L*yr+q-1L
}
quarter_label <- function(q) paste0(q%/%4,'-Q',q%%4+1)
lag_q <- function(x,q,k=1L) x[match(q-k,q)]
jsonstat <- function(file) {
  j <- jsonlite::fromJSON(file,simplifyVector=FALSE)
  ids <- unlist(j$id); sizes <- unlist(j$size); flat <- as.integer(names(j$value))
  out <- data.frame(value=as.numeric(unlist(j$value)),row.names=NULL)
  for(i in seq_along(ids)) {
    index <- unlist(j$dimension[[ids[i]]]$category$index)
    stride <- if(i==length(ids)) 1 else prod(sizes[(i+1):length(ids)])
    out[[ids[i]]] <- names(index)[match((flat%/%stride)%%sizes[i],index)]
  }
  out
}
read_series <- function(file,key,how='quarter') {
  z <- read.csv(paste0('data/raw/',file,'.csv'),check.names=FALSE)
  z <- z[z$KEY==key,]; stopifnot(nrow(z)>0,!anyDuplicated(z$TIME_PERIOD))
  z <- z[order(z$TIME_PERIOD),]; z$q <- quarter_id(z$TIME_PERIOD)
  # Non-numeric suppressed values remain missing. Flags retained in source audit.
  z$OBS_VALUE <- suppressWarnings(as.numeric(z$OBS_VALUE))
  a <- do.call(rbind,lapply(split(z,z$q),function(v) {
    expected <- if(how=='quarter') 1L else 3L
    good <- nrow(v)==expected && all(is.finite(v$OBS_VALUE))
    value <- if(!good) NA_real_ else switch(how,quarter=v$OBS_VALUE[1],
      mean=mean(v$OBS_VALUE),end=tail(v$OBS_VALUE,1),sum=sum(v$OBS_VALUE))
    data.frame(q=v$q[1],value=value)
  }))
  attr(a,'audit') <- data.frame(key=key,title=z$TITLE[1],aggregation=how,
    start=min(z$TIME_PERIOD),end=max(z$TIME_PERIOD),observations=nrow(z),
    missing=sum(!is.finite(z$OBS_VALUE)),flags=paste(unique(z$OBS_STATUS),collapse=';'))
  a
}
build_data <- function() {
  ratios <- function(code) paste0('SUP.Q.GR.W0._Z.',code,'._T.SII._Z._Z._Z.PCT.C')
  levels <- function(code) paste0('SUP.Q.GR.W0._Z.',code,'._T.SII._Z.ALL.LE.E.C')
  spec <- list(tier1=c('supervisory_items',ratios('I4002'),'quarter'),
    capital=c('supervisory_levels',levels('O1000'),'quarter'),
    rwa=c('supervisory_levels',levels('E0000'),'quarter'),
    npl=c('supervisory_items',ratios('I7000'),'quarter'),
    loans=c('nfc_loans','BSI.M.GR.N.A.A20.A.1.U6.2240.Z01.E','end'),
    transactions=c('loan_measures','BSI.M.GR.N.A.A20.A.4.U6.2240.Z01.E','sum'),
    loanrate=c('nfc_rates','MIR.M.GR.B.A2I.AM.R.A.2240.EUR.N','mean'),
    hicp=c('hicp','ICP.M.GR.N.000000.4.INX','mean'),
    greek_yield=c('greek_yield','IRS.M.GR.L.L40.CI.0000.EUR.N.Z','mean'),
    german_yield=c('german_yield','IRS.M.DE.L.L40.CI.0000.EUR.N.Z','mean'),
    euribor=c('euribor','FM.M.U2.EUR.RT.MM.EURIBOR3MD_.HSTA','mean'))
  series <- lapply(spec,function(s) read_series(s[1],s[2],s[3]))
  audit <- do.call(rbind,lapply(series,attr,'audit')); audit$variable <- names(spec)
  g <- jsonstat('data/raw/gdp.json')
  g <- g[g$unit=='CLV20_MEUR' & g$s_adj=='SCA',]
  stopifnot(nrow(g)>0,!anyDuplicated(g$time))
  series$gdp <- data.frame(q=quarter_id(g$time),value=g$value)
  audit <- rbind(audit,data.frame(key='namq_10_gdp.Q.CLV20_MEUR.SCA.B1GQ.EL',
    title='GDP chain linked volumes 2020 million euro, seasonally and calendar adjusted',
    aggregation='quarter',start=min(g$time),end=max(g$time),observations=nrow(g),
    missing=sum(!is.finite(g$value)),flags='See frozen JSON status field',variable='gdp'))
  d <- data.frame(q=seq(min(series$gdp$q),max(series$gdp$q)))
  for(n in names(series)) d[[n]] <- series[[n]]$value[match(d$q,series[[n]]$q)]
  d$date <- quarter_label(d$q)
  d$spread <- d$loanrate-d$euribor
  d$sovereign <- d$greek_yield-d$german_yield
  d$dgdp <- 100*log(d$gdp/lag_q(d$gdp,d$q))
  d$dloans <- 100*log(d$loans/lag_q(d$loans,d$q))
  d$inflation <- 100*log(d$hicp/lag_q(d$hicp,d$q))
  for(v in c('tier1','spread','sovereign','euribor')) d[[paste0('d',v)]] <- d[[v]]-lag_q(d[[v]],d$q)
  # Exact symmetric two-factor decomposition of change in 100*C/R.
  c0 <- lag_q(d$capital,d$q); r0 <- lag_q(d$rwa,d$q)
  d$capital_contribution <- 50*(d$capital-c0)*(1/d$rwa+1/r0)
  d$rwa_contribution <- 50*(d$capital+c0)*(1/d$rwa-1/r0)
  d$ratio_identity_error <- d$tier1-100*d$capital/d$rwa
  write.csv(audit,'results/data_audit.csv',row.names=FALSE)
  write.csv(d,'data/processed/quarterly.csv',row.names=FALSE)
  write.csv(d[is.finite(d$tier1),c('date','tier1','capital','rwa','dtier1',
    'capital_contribution','rwa_contribution','ratio_identity_error')],
    'results/capital_decomposition.csv',row.names=FALSE)
  d
}
make_lp <- function(d,outcome,h=0,lags=1,start=2015*4+1,exclude=integer(),placebo=FALSE) {
  controls <- c('dgdp','dloans','dspread','inflation','dsovereign','deuribor','dtier1')
  X <- do.call(cbind,lapply(seq_len(lags),function(k) {
    a <- sapply(controls,function(v) lag_q(d[[v]],d$q,k+as.integer(placebo)))
    colnames(a) <- paste0(controls,'_lag',k+as.integer(placebo)); a
  }))
  X <- cbind(X,q2=as.integer(d$q%%4==1),q3=as.integer(d$q%%4==2),q4=as.integer(d$q%%4==3))
  response <- function(j) {
    if(placebo) return(lag_q(d$dgdp,d$q,1))
    if(outcome=='transactions') return(vapply(seq_len(nrow(d)),function(i) {
      ix <- match(d$q[i]+0:j,d$q); denom <- lag_q(d$loans,d$q)[i]
      if(anyNA(ix)) NA_real_ else 100*sum(d$transactions[ix])/denom
    },numeric(1)))
    lead <- d[[outcome]][match(d$q+j,d$q)]; base <- lag_q(d[[outcome]],d$q)
    if(outcome=='spread') 100*(lead-base) else 100*log(lead/base)
  }
  y <- response(h); y0 <- response(0); treat <- d$dtier1
  low <- d$q-lags-1L-as.integer(placebo); high <- d$q+h
  valid <- complete.cases(X,y,y0,treat) & d$q>=start
  if(length(exclude)) valid <- valid & !vapply(seq_along(low),function(i)
    any(exclude>=low[i] & exclude<=high[i]),logical(1))
  list(X=X[valid,,drop=FALSE],y=y[valid],y0=y0[valid],d=treat[valid],
       q=d$q[valid],low=low[valid],high=high[valid],lags=lags+as.integer(placebo),h=h)
}
