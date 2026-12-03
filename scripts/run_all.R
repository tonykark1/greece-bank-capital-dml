# Invoke from the project root using Rscript --vanilla scripts/run_all.R.
source('scripts/bootstrap.R')
renv::snapshot(project='.',library=.libPaths(),type='explicit',prompt=FALSE)
for(folder in c('data/raw','data/processed','results','figures'))dir.create(folder,recursive=TRUE,showWarnings=FALSE)
for(file in c('sources','data','dml','simulation','empirical','diagnostics','report'))source(paste0('R/',file,'.R'))
started<-Sys.time();registry<-ensure_sources();d<-build_data()
source('tests/test_core.R')
estimates<-run_empirical(d)
B<-as.integer(Sys.getenv('GREECE_MC','500'));stopifnot(is.finite(B),B>=2)
simulation<-run_simulation(B=B)
build_diagnostics(d,estimates);checks<-build_checks(d,estimates,simulation)
save_provenance(registry)
write.csv(data.frame(started=as.character(started),finished=as.character(Sys.time()),
  elapsed_seconds=as.numeric(difftime(Sys.time(),started,units='secs')),mc_per_size=B,
  estimation_rows=nrow(estimates),successful=sum(estimates$status=='ok'),infeasible=sum(estimates$status=='infeasible'),
  errors=sum(estimates$status=='error')), 'results/run_metadata.csv',row.names=FALSE)
render_report(d,estimates,simulation,checks)
stopifnot(!any(estimates$status=='error'),!any(checks$status=='fail'))
cat('Completed: report.html and NONTECHNICAL_SUMMARY.md\n')
