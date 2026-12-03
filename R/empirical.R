run_empirical <- function(d) {
  methods <- list(main_rcf_gold=list(),rcf_rmse=list(metric='rmse'),
    blocked_gold=list(method='blocked'),forward_gold=list(method='forward'),
    nlo_gold_K6=list(method='nlo',K=6),nlo_gold_K4=list(method='nlo'),
    random_unpurged=list(method='random'),rcf_K6=list(K=6),
    rcf_two_lags=list(lags=2),rcf_gap2=list(extra=2),rcf_fold_average=list(aggregation='fold'),
    rcf_bw4=list(bandwidth=4),rcf_no_covid=list(exclude=2020*4+0:7),
    rcf_start2017=list(start=2017*4),ols=list(method='ols'))
  rows<-list();fits<-list();audits<-list();profiles<-list()
  add <- function(outcome,h,method,z,a) {
    good <- z$status=='ok'; id<-paste(outcome,h,method,sep='__')
    rows[[length(rows)+1L]] <<- data.frame(outcome=outcome,horizon=h,method=method,status=z$status,
      reason=if(is.null(z$reason))''else z$reason,available=length(a$q),used=if(good)z$n else NA,
      first=if(good)quarter_label(min(z$q))else NA,last=if(good)quarter_label(max(z$q))else NA,
      effect_50bp=if(good).5*z$theta else NA,se_50bp=if(good).5*z$se else NA,
      lower=if(good).5*(z$theta-qnorm(.975)*z$se)else NA,
      upper=if(good).5*(z$theta+qnorm(.975)*z$se)else NA,
      treatment_rms=if(good)z$treatment_rms else NA,
      largest_score_share=if(good)z$largest_score_share else NA)
    fits[[id]] <<- z
    if(!is.null(z$audit)) audits[[id]] <<- cbind(id=id,z$audit)
    if(!is.null(z$profiles)) profiles[[id]] <<- cbind(id=id,z$profiles)
  }
  safe <- function(expr) tryCatch(expr,error=function(e)list(status='error',reason=conditionMessage(e)))
  for(outcome in c('gdp','loans','spread','transactions')) for(h in 0:4) {
    for(method in names(methods)) {
      spec<-methods[[method]]
      data_args<-spec[intersect(names(spec),c('lags','start','exclude'))]
      fit_args<-spec[setdiff(names(spec),c('lags','start','exclude'))]
      a<-do.call(make_lp,c(list(d=d,outcome=outcome,h=h),data_args))
      z<-if(method=='ols')safe(estimate_ols(a))else safe(do.call(estimate_dml,c(list(a=a),fit_args)))
      add(outcome,h,method,z,a)
    }
    # Compare RCF and OLS on exactly the dates that forward CF can evaluate.
    forward<-fits[[paste(outcome,h,'forward_gold',sep='__')]]
    if(forward$status=='ok') {
      a<-make_lp(d,outcome,h)
      add(outcome,h,'rcf_matched_forward',safe(estimate_dml(a,evaluation=forward$q)),a)
      add(outcome,h,'ols_matched_forward',safe(estimate_ols(a,evaluation=forward$q)),a)
    }
    cat('Greek estimates:',outcome,'h=',h,'complete\n')
  }
  # Extra long horizons remain explicitly exploratory.
  for(h in 5:8) {a<-make_lp(d,'gdp',h);add('gdp',h,'rcf_K6_long',safe(estimate_dml(a,K=6)),a)}
  # Pre-treatment association: controls are pushed back to t-2 or earlier.
  a<-make_lp(d,'gdp',0,placebo=TRUE)
  add('gdp_placebo',-1,'main_rcf_gold',safe(estimate_dml(a)),a)
  add('gdp_placebo',-1,'ols',safe(estimate_ols(a)),a)
  # Omit complete information windows touching each year, with fixed specification.
  for(year in 2015:2025) for(h in c(0,2)) {
    a<-make_lp(d,'gdp',h,exclude=year*4+0:3)
    add('gdp',h,paste0('omit_',year),safe(estimate_dml(a)),a)
  }
  # Ratio numerator/denominator channels are descriptive, not identified shocks.
  for(channel in c('capital_contribution','rwa_contribution')) for(h in 0:4) {
    a<-make_lp(d,'gdp',h);a$d<-d[[channel]][match(a$q,d$q)]
    add(paste0('gdp_',channel),h,'main_rcf_gold',safe(estimate_dml(a)),a)
  }
  result<-do.call(rbind,rows)
  write.csv(result,'results/estimates.csv',row.names=FALSE)
  write.csv(do.call(rbind,audits),'results/fold_audit.csv',row.names=FALSE)
  write.csv(do.call(rbind,profiles),'results/tuning_profiles.csv',row.names=FALSE)
  saveRDS(fits,'results/empirical_fits.rds')
  result
}
