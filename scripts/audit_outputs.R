source('scripts/bootstrap.R')
checks<-list()
record<-function(name,ok,detail='') {
  checks[[length(checks)+1L]]<<-data.frame(check=name,passed=isTRUE(ok),detail=detail)
  if(!isTRUE(ok))stop(name,': ',detail)
}
e<-read.csv('results/estimates.csv');s<-read.csv('results/simulation_summary.csv');raw<-read.csv('results/simulation_draws.csv')
run<-read.csv('results/simulation_run.csv');B<-run$replications
record('complete simulation grid',nrow(raw)==2*7*B && nrow(s)==14 && all(s$attempted==B))
record('all Monte Carlo statuses accounted for',all(raw$status %in% c('ok','infeasible','error')))
record('unique Monte Carlo cells',!anyDuplicated(raw[,c('n','replication','method')]))
for(i in seq_len(nrow(s))) {
  z<-s[i,];a<-raw[raw$n==z$n & raw$method==z$method & raw$status=='ok',]
  coverage<-mean(abs(a$estimate-.5)<=qnorm(.975)*a$se)
  values<-c(mean(a$estimate-.5),sqrt(mean((a$estimate-.5)^2)),coverage,mean(a$used/a$n))
  expected<-unlist(z[,c('bias','rmse','coverage','sample_efficiency')],use.names=FALSE)
  record(paste('independent MC aggregation',z$n,z$method),nrow(a)==z$successful && max(abs(values-expected))<1e-10)
}
ok<-e$status=='ok';crit<-qnorm(.975)
record('empirical confidence interval arithmetic',all(is.finite(e$effect_50bp[ok])) && all(e$se_50bp[ok]>=0) &&
  max(abs(e$lower[ok]-(e$effect_50bp[ok]-crit*e$se_50bp[ok])))<1e-10 &&
  max(abs(e$upper[ok]-(e$effect_50bp[ok]+crit*e$se_50bp[ok])))<1e-10)
record('no numerical estimator errors',!any(e$status=='error'))
record('infeasible estimates retain missing values and reasons',all(is.na(e$effect_50bp[!ok])) && all(nzchar(e$reason[!ok])))
r<-read.csv('results/replication_check.csv');record('official numerical checks pass',all(r$status[r$target_type=='official data identity']=='pass'))
record('Greek estimates have no fabricated published target',all(is.na(r$published_or_target[r$target_type=='new Greek estimate'])))
text<-paste(readLines('report.html',warn=FALSE,encoding='UTF-8'),collapse='\n')
record('six standalone embedded figures',length(gregexpr('data:image/png;base64,',text,fixed=TRUE)[[1]])==6)
record('reported simulation size matches results',grepl(paste0(B,' replications at each'),text,fixed=TRUE))
record('report contains no pending verification message',!grepl('has not yet been recorded',text,fixed=TRUE))
write.csv(do.call(rbind,checks),'results/output_audit.csv',row.names=FALSE)
cat(length(checks),'output checks passed\n')
