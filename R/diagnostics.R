build_diagnostics <- function(d,estimates) {
  fits<-readRDS('results/empirical_fits.rds'); rows<-list(); obs<-list()
  for(outcome in c('gdp','loans','spread','transactions')) for(h in 0:4) {
    id<-paste(outcome,h,'main_rcf_gold',sep='__');z<-fits[[id]]
    if(z$status!='ok')next
    a<-make_lp(d,outcome,h); ix<-match(z$q,a$q)
    denominator<-sum((a$d[ix]-mean(a$d[ix]))^2)
    row<-data.frame(outcome=outcome,horizon=h,n=z$n,
      treatment_oos_r2=1-sum(z$v^2)/denominator,
      outcome_oos_r2=1-sum(z$u^2)/sum((a$y[ix]-mean(a$y[ix]))^2),
      residual_to_observed_treatment_rms=sqrt(mean(z$v^2)/mean(a$d[ix]^2)),
      largest_score_share=z$largest_score_share,
      largest_score_date=quarter_label(z$q[which.max(z$influence^2)]))
    rows[[length(rows)+1L]]<-row
    obs[[length(obs)+1L]]<-data.frame(outcome=outcome,horizon=h,date=quarter_label(z$q),
      observed_treatment=a$d[ix],predicted_treatment=a$d[ix]-z$v,
      observed_outcome=a$y[ix],predicted_outcome=a$y[ix]-z$u,
      treatment_residual=z$v,outcome_residual=z$u,influence=z$influence,fold=z$fold)
  }
  write.csv(do.call(rbind,rows),'results/nuisance_diagnostics.csv',row.names=FALSE)
  write.csv(do.call(rbind,obs),'results/nuisance_predictions.csv',row.names=FALSE)
  dates<-data.frame(date=d$date,tier1=d$tier1,lagged_inflation=lag_q(d$inflation,d$q),
    lagged_spread_change=lag_q(d$dspread,d$q),lagged_sovereign_change=lag_q(d$dsovereign,d$q),
    usable_main_h0=d$q %in% make_lp(d,'gdp',0)$q)
  write.csv(dates[is.finite(d$tier1),],'results/sample_calendar.csv',row.names=FALSE)
  invisible(rows)
}
build_checks <- function(d,estimates,simulation) {
  rows<-list()
  add<-function(target,type,source,published,reproduced,note,tolerance=NA_real_) {
    diff<-abs(reproduced-published)
    rows[[length(rows)+1L]] <<- data.frame(target=target,target_type=type,source=source,
      published_or_target=published,reproduced=reproduced,absolute_discrepancy=diff,
      relative_discrepancy=if(is.finite(published)&&published!=0)diff/abs(published)else NA_real_,
      tolerance=tolerance,status=if(!is.finite(diff))'not comparable'else if(is.na(tolerance))'diagnostic'else
        if(diff<=tolerance)'pass'else'fail',note=note)
  }
  for(i in which(is.finite(d$tier1))) add(paste0('Tier1_',d$date[i]),'official data identity',
    'ECB SUP I4002 versus 100 * O1000 / E0000',d$tier1[i],100*d$capital[i]/d$rwa[i],
    'Independent reported capital and risk exposure levels; tolerance covers 2-decimal ratio rounding.',.0051)
  g<-jsonstat('data/raw/gdp.json');g<-g[g$unit=='CLV_PCH_PRE'&g$s_adj=='SCA',]
  direct<-100*(d$gdp/lag_q(d$gdp,d$q)-1)
  for(i in seq_len(nrow(g))) {
    j<-match(quarter_id(g$time[i]),d$q)
    if(is.finite(direct[j]))add(paste0('GDP_growth_',g$time[i]),'official data identity','Eurostat namq_10_gdp CLV_PCH_PRE SCA',
      g$value[i],direct[j],'Arithmetic quarterly growth check; estimation uses cumulative log changes.',.051)
  }
  for(i in which(estimates$method=='main_rcf_gold' & estimates$outcome %in% c('gdp','loans','spread','transactions'))) {
    z<-estimates[i,]
    add(paste(z$outcome,'h',z$horizon,sep='_'),'new Greek estimate','Greek adaptation; no published Greek target',
      NA_real_,z$effect_50bp,paste(z$status,z$reason,'Italy differs in country, sample, specification and identification.'))
  }
  for(i in seq_len(nrow(simulation))) {
    z<-simulation[i,]
    add(paste0('PLR_mean_',z$n,'_',z$method),'known simulation truth','New stationary PLR diagnostic',.5,.5+z$bias,
      paste('Monte Carlo SE of mean:',format(z$bias_mcse,digits=5)))
    add(paste0('PLR_coverage_',z$n,'_',z$method),'nominal coverage target','95% pointwise normal intervals',.95,z$coverage,
      paste('Monte Carlo SE of coverage:',format(z$coverage_mcse,digits=5),'; not a paper replication target.'))
  }
  out<-do.call(rbind,rows);write.csv(out,'results/replication_check.csv',row.names=FALSE)
  out
}
