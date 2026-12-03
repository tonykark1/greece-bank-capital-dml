# Run in a fresh --vanilla process. Does not replace saved estimates while checking.
source('scripts/bootstrap.R')
for(file in c('sources','data','dml','simulation','empirical'))source(paste0('R/',file,'.R'))
ensure_sources();d<-build_data();before<-read.csv('results/estimates.csv')
baseline<-read.csv('results/reproduction_baseline.csv')
actual<-unname(tools::md5sum(baseline$file))
stopifnot(identical(tolower(actual),tolower(baseline$md5)))
# Capture generated files in a temporary workspace so a failed verification
# cannot silently overwrite the published results.
origin<-getwd();scratch<-tempfile('greece-reproduction-');dir.create(scratch);dir.create(file.path(scratch,'results'))
setwd(scratch);after<-tryCatch(run_empirical(d),finally=setwd(origin))
stopifnot(isTRUE(all.equal(before,after,check.attributes=FALSE,tolerance=1e-10)))
raw<-read.csv('results/simulation_draws.csv'); examples<-raw[raw$replication %in% c(1L,500L),]
errors<-vapply(seq_len(nrow(examples)),function(i) {
  z<-examples[i,];a<-simulate_plr(z$n,z$seed)
  fit<-if(z$method=='oracle')c(list(status='ok'),score_estimate(a$oracle_u,a$oracle_v,a$q,rep(1,z$n),1))else
    do.call(estimate_dml,c(list(a=a),simulation_methods[[z$method]]))
  stopifnot(fit$status==z$status)
  if(fit$status!='ok')return(0)
  max(abs(c(fit$theta-z$estimate,fit$se-z$se)))
},numeric(1))
stopifnot(all(errors<1e-10))
write.csv(data.frame(check=c('all empirical rows repeated','all methods: first and final Monte Carlo draws repeated'),
  compared=c(nrow(before),nrow(examples)),passed=TRUE,max_absolute_discrepancy=c(
    max(abs(before$effect_50bp-after$effect_50bp),na.rm=TRUE),max(errors))),
  'results/reproducibility.csv',row.names=FALSE)
reproduction<-read.csv('results/reproducibility.csv')
reproduction<-rbind(reproduction,data.frame(check='all 7000 saved Monte Carlo results match baseline hashes',
  compared=nrow(raw),passed=TRUE,max_absolute_discrepancy=0))
write.csv(reproduction,'results/reproducibility.csv',row.names=FALSE)
cat('Clean-session empirical and seeded simulation reproduction verified.\n')
