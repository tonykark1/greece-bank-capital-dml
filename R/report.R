# All displayed numbers are read from computed results; no hand-entered IRFs.
esc <- function(x) {
  x<-gsub('&','&amp;',as.character(x),fixed=TRUE)
  x<-gsub('<','&lt;',x,fixed=TRUE);gsub('>','&gt;',x,fixed=TRUE)
}
table_html <- function(d,digits=3) {
  for(i in seq_along(d)) if(is.numeric(d[[i]])) d[[i]]<-ifelse(is.finite(d[[i]]),formatC(d[[i]],digits=digits,format='f'),'NA')
  rows<-apply(d,1,function(x)paste0('<tr>',paste0('<td>',esc(x),'</td>',collapse=''),'</tr>'))
  paste0('<div class="table-wrap"><table><thead><tr>',paste0('<th>',esc(names(d)),'</th>',collapse=''),
    '</tr></thead><tbody>',paste(rows,collapse=''),'</tbody></table></div>')
}
png_start <- function(file,w=1600,h=1100) {
  png(file,width=w,height=h,res=150,type='cairo')
  par(family='sans',las=1,mar=c(4.5,4.5,3.2,1),col.axis='#334155',col.lab='#334155',fg='#334155',cex=.9)
}
make_figures <- function(d,e,s) {
  dir.create('figures',showWarnings=FALSE)
  colors<-c(main_rcf_gold='#075985',ols='#b45309')
  labels<-c(gdp='Real GDP (%)',loans='Nominal corporate loan stock (%)',spread='Borrowing-cost spread (bp)',transactions='Loan transactions (% of initial stock)')
  png_start('figures/main_irfs.png');par(mfrow=c(2,2),oma=c(2,0,0,0))
  for(out in names(labels)) {
    z<-e[e$outcome==out & e$method %in% names(colors) & e$horizon %in% 0:4 & e$status=='ok',]
    plot(NA,xlim=c(0,4),ylim=range(c(z$lower,z$upper,0)),xlab='Horizon (quarters)',ylab='Association with +50 bp',main=labels[out])
    abline(h=0,col='#94a3b8',lty=3)
    for(method in rev(names(colors))) {
      a<-z[z$method==method,];a<-a[order(a$horizon),]
      if(nrow(a)) {
        polygon(c(a$horizon,rev(a$horizon)),c(a$lower,rev(a$upper)),col=adjustcolor(colors[method],.12),border=NA)
        lines(a$horizon,a$effect_50bp,col=colors[method],lwd=2);points(a$horizon,a$effect_50bp,col=colors[method],pch=16)
      }
    }
    legend('topright',c('RCF-Goldilocks','OLS'),col=colors,lty=1,bty='n',cex=.8)
  }
  mtext('Pointwise 95% intervals; missing RCF horizons are infeasible.',side=1,outer=TRUE,line=0,cex=.75)
  dev.off()
  methods<-c('main_rcf_gold','rcf_rmse','blocked_gold','forward_gold','nlo_gold_K6','random_unpurged','rcf_K6',
    'rcf_two_lags','rcf_gap2','rcf_fold_average','rcf_bw4','rcf_no_covid','rcf_start2017','ols')
  png_start('figures/gdp_robustness.png',1900,1000);par(mfrow=c(1,2),mar=c(4.5,9.2,3,1))
  for(h in c(0,2)) {
    z<-e[e$outcome=='gdp' & e$horizon==h,];z<-z[match(methods,z$method),];ok<-z$status=='ok';pos<-rev(seq_along(methods))
    lim<-range(c(z$lower[ok],z$upper[ok],0))
    plot(NA,xlim=lim,ylim=c(.5,length(methods)+.5),yaxt='n',ylab='',xlab='GDP association with +50 bp (%)',main=paste('Horizon',h))
    axis(2,at=pos,labels=methods,cex.axis=.76);abline(v=0,col='#94a3b8',lty=3)
    segments(z$lower[ok],pos[ok],z$upper[ok],pos[ok],col='#075985',lwd=1.5)
    points(z$effect_50bp[ok],pos[ok],pch=16,col='#075985')
    if(any(!ok))text(rep(lim[2],sum(!ok)),pos[!ok],'infeasible',adj=1,col='#9f1239',cex=.72)
  };dev.off()
  cap<-d[is.finite(d$tier1),];t<-cap$q/4
  png_start('figures/capital_decomposition.png',1600,1000);par(mfrow=c(2,1))
  plot(t,cap$tier1,type='l',col='#075985',lwd=2,xlab='',ylab='Tier 1 ratio (%)',main='Greek significant institutions: ratio and accounting contributions')
  plot(t,cap$capital_contribution,type='h',lwd=3,col='#075985',xlab='Year',ylab='Quarterly contribution (pp)',
    ylim=range(c(cap$capital_contribution,cap$rwa_contribution),na.rm=TRUE))
  lines(t+.03,cap$rwa_contribution,type='h',lwd=3,col='#b45309');abline(h=0,col='#94a3b8')
  legend('topright',c('Capital numerator','Risk-exposure denominator'),col=c('#075985','#b45309'),lwd=3,bty='n');dev.off()
  p<-read.csv('results/nuisance_predictions.csv');p<-p[p$outcome=='gdp' & p$horizon==0,]
  png_start('figures/nuisance_predictions.png',1500,800)
  matplot(quarter_id(p$date)/4,cbind(p$observed_treatment,p$predicted_treatment),type='l',lty=c(1,2),lwd=2,
    col=c('#075985','#be123c'),xlab='Year',ylab='Quarterly capital-ratio change (pp)',main='Main GDP model: extreme held-out predictions signal instability')
  abline(h=0,col='#94a3b8');legend('bottomleft',c('Observed change','Held-out prediction'),col=c('#075985','#be123c'),lty=c(1,2),bty='n');dev.off()
  png_start('figures/simulation_comparison.png',1600,1150);par(mfrow=c(2,2),mar=c(7.5,4.5,3,1))
  for(n in sort(unique(s$n))) for(metric in c('bias','coverage')) {
    z<-s[s$n==n,];z<-z[order(z$method),];at<-seq_len(nrow(z));v<-z[[metric]];err<-1.96*z[[paste0(metric,'_mcse')]]
    reference<-if(metric=='bias')0 else .95
    plot(at,v,ylim=range(c(v-err,v+err,reference)),xaxt='n',pch=16,col='#075985',xlab='',ylab=metric,main=paste('Synthetic PLR: n =',n))
    axis(1,at=at,labels=z$method,las=2,cex.axis=.72)
    arrows(at,v-err,at,v+err,angle=90,code=3,length=.03,col='#075985');abline(h=reference,lty=2,col='#b45309')
  };dev.off()
  png_start('figures/sample_efficiency.png',1600,900);par(mfrow=c(1,2),mar=c(7.5,4.5,3,1))
  z<-e[e$outcome=='gdp' & e$horizon==0 & e$method %in% methods,];z<-z[match(methods,z$method),]
  barplot(z$used/z$available,names.arg=z$method,las=2,cex.names=.63,col='#075985',ylim=c(0,1),ylab='Evaluation share',main='Greek GDP, horizon 0')
  sm<-xtabs(sample_efficiency~method+n,s)
  barplot(t(sm),beside=TRUE,las=2,cex.names=.65,col=c('#075985','#b45309'),ylim=c(0,1.18),ylab='Evaluation share',main='Synthetic diagnostic')
  legend('topright',c('n=40','n=200'),fill=c('#075985','#b45309'),bty='n',horiz=TRUE,cex=.8);dev.off()
}
embed_figure <- function(name,caption) {
  file<-paste0('figures/',name,'.png')
  paste0('<figure><img alt="',esc(caption),'" src="data:image/png;base64,',
    jsonlite::base64_enc(readBin(file,'raw',n=file.info(file)$size)),'"><figcaption>',esc(caption),'</figcaption></figure>')
}
render_report <- function(d,e,s,checks) {
  make_figures(d,e,s)
  pick<-function(out,h,method='main_rcf_gold')e[e$outcome==out & e$horizon==h & e$method==method,]
  f<-function(x)formatC(x,format='f',digits=2)
  h0<-pick('gdp',0);h2<-pick('gdp',2);ols<-pick('gdp',0,'ols');placebo<-pick('gdp_placebo',-1)
  alt<-pick('gdp',2,'rcf_start2017');cap<-d[is.finite(d$tier1),];first<-cap[1,];last<-tail(cap,1)
  tests<-read.csv('results/tests.csv');run<-read.csv('results/simulation_run.csv');audit<-read.csv('results/data_audit.csv')
  diag<-read.csv('results/nuisance_diagnostics.csv');dg<-diag[diag$outcome=='gdp' & diag$horizon==0,]
  sim<-s[s$method=='rcf_gold',];sim<-sim[order(sim$n),]
  paragraphs<-list(
    'Why does bank capital matter?'='Capital helps banks absorb losses and continue supporting the economy. But a capital ratio can rise because banks raise capital or because the measured risks on their balance sheets fall. These changes can have different implications for lending and growth.',
    'What did we study?'=paste0('We assembled official Greek banking and economic data for ',first$date,' to ',last$date,'. The capital series contains ',nrow(cap),' quarters; the main same-quarter GDP model uses ',h0$used,' observations after accounting for missing data and past conditions. We used machine learning to adjust for earlier economic conditions, then examined how capital-ratio changes were associated with GDP, corporate loans and borrowing costs.'),
    'What did the data show?'=paste0('The Tier 1 capital ratio rose from ',f(first$tier1),'% to ',f(last$tier1),'%. Reported capital rose by ',f(100*(last$capital/first$capital-1)),'% while risk-weighted exposures fell by ',f(100*(1-last$rwa/first$rwa)),'%. Both sides of the ratio matter. In the main model, a half-percentage-point rise in the ratio is associated with a ',f(h0$effect_50bp),'% same-quarter GDP change. At two quarters, the estimate is ',f(h2$effect_50bp),'%, with an approximate interval from ',f(h2$lower),'% to ',f(h2$upper),'%.'),
    'How much confidence should we place in this?'=paste0('The results change substantially across reasonable choices. A simpler regression gives a same-quarter estimate of ',f(ols$effect_50bp),'%. Starting the sample in 2017 produces an extreme two-quarter estimate of ',f(alt$effect_50bp),'%, accompanied by unstable predictions. A placebo also finds an association of ',f(placebo$effect_50bp),'% with GDP changes that occurred before the capital-ratio change. These are warning signs for a causal interpretation.'),
    'What did the simulations add?'=paste0('We tested the methods on ',run$replications,' simulated datasets at each of two sample sizes, where the true effect is known. The main method\'s nominal 95% intervals included the truth only ',f(100*sim$coverage[1]),'% of the time with ',sim$n[1],' observations and ',f(100*sim$coverage[2]),'% with ',sim$n[2],'. This suggests that the reported intervals can overstate precision in this diagnostic setting. The simulations do not reproduce Greek crises or validate the Greek causal interpretation.'),
    'What follows for policy?'='The study does not establish that higher Greek capital requirements cause a particular increase or decline in GDP or lending. Capital ratios respond to profits, loan sales, risk weights and economic conditions as well as regulation. Better policy evidence would require more consistent observations and a credible way to isolate regulatory decisions from these other forces. The contribution here is a reproducible evidence base with its weaknesses made visible. Several longer-horizon and crisis-exclusion specifications have too little training data and are reported as infeasible.')
  heading<-'Greek bank capital and the economy: what the data can tell us'
  summary<-c(paste0('# ',heading),'','Independent policy-research summary. Inspired by the accessible style of the ECB Research Bulletin; not an ECB publication or endorsement.','',
    unlist(lapply(names(paragraphs),function(n)c(paste0('## ',n),'',paragraphs[[n]],''))),
    'Sources: ECB supervisory, monetary and interest-rate statistics; Eurostat quarterly national accounts. Method adapted from Ciganovic, D’Amario and Tancioni (2026). See report.html and README.md for methods, numerical results and source links.')
  writeLines(summary,'NONTECHNICAL_SUMMARY.md',useBytes=TRUE)
  summary_html<-paste0('<h1>',heading,'</h1>',paste(vapply(names(paragraphs),function(n)paste0('<h2>',esc(n),'</h2><p>',esc(paragraphs[[n]]),'</p>'),character(1)),collapse=''))
  main<-e[e$method=='main_rcf_gold' & e$outcome %in% c('gdp','loans','spread','transactions'),]
  displayed<-c('outcome','horizon','method','status','used','effect_50bp','lower','upper','reason')
  official<-checks[checks$target_type=='official data identity',]
  mx<-aggregate(absolute_discrepancy~source,official,max)
  repro<-if(file.exists('results/reproducibility.csv'))table_html(read.csv('results/reproducibility.csv'),12)else '<p>Independent rerun verification has not yet been recorded.</p>'
  html<-c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Greek bank capital: R research report</title>',
    '<style>body{font:17px/1.65 system-ui,sans-serif;color:#17324a;background:#eef3f6;margin:0}main{max-width:1080px;margin:auto;background:white;padding:48px}h1{font-size:38px;line-height:1.15}h2{font-size:25px;margin-top:38px}h3{font-size:20px}.eyebrow{font-size:12px;letter-spacing:.1em;color:#516579;text-transform:uppercase}.notice{background:#fff4df;border-left:5px solid #b7791f;padding:18px 22px}table{border-collapse:collapse;font-size:12px;width:100%;line-height:1.45}td,th{padding:8px;border-bottom:1px solid #dbe3ea;text-align:left;vertical-align:top}th{background:#e9f0f5}.table-wrap{overflow:auto}img{width:100%;height:auto}figure{margin:30px 0}figcaption{font-size:13px;color:#516579}details{margin:20px 0}summary{cursor:pointer;font-weight:600}a{color:#075985}pre{background:#edf2f7;padding:16px;overflow:auto}footer{font-size:13px;border-top:1px solid #dbe3ea;margin-top:40px;padding-top:18px}@media(max-width:700px){main{padding:22px}h1{font-size:30px}}</style></head><body><main>',
    '<div class="eyebrow">Independent research | Greece | R implementation | Data vintage: 14 September 2026</div>',summary_html,
    '<div class="notice"><strong>Interpretation:</strong> this is an exploratory Greek application. Computational checks do not establish causal identification. Sensitivity, extreme nuisance predictions, the pre-treatment placebo and simulated undercoverage all limit the conclusions.</div>',
    '<h2>Data and accounting checks</h2><p>Tier 1 capital refers to consolidated significant institutions in a changing sample. Domestic corporate credit has a different perimeter. All dates retain their original quarterly positions; incomplete monthly quarters remain missing. The initial suppressed interest-rate series was replaced, before estimation, with the continuous corporate borrowing-cost indicator.</p>',
    table_html(audit[,c('variable','start','end','observations','missing','aggregation')],0),
    '<p>Loan stocks are nominal and can move with transfers, write-offs and reclassifications. The transactions sensitivity uses financial flows, not gross new lending or a fully securitisation-adjusted credit index. HICP is unadjusted for seasonality; quarterly indicators enter the model. Revised data support retrospective analysis, not a real-time forecasting exercise.</p>',
    embed_figure('capital_decomposition','An exact symmetric accounting decomposition attributes quarterly ratio changes to capital and risk-exposure components, using independently reported levels.'),
    '<h2>Methodology</h2><p>Separate Lasso models predict the outcome and capital-ratio change from lagged controls. Their held-out residuals u and v enter the orthogonal score v(u − theta v). The main pooled estimate is sum(vu)/sum(v²); equal-weight fold slopes are a sensitivity. Orthogonality reduces first-order nuisance error under assumptions but does not identify a regulatory shock.</p>',
    '<p>RCF selects the larger chronological auxiliary side and reverses the right side without redefining lagged features. The Greek adaptation purges overlapping full information windows [t−lags−1, t+h]. Tuning uses h=0 labels within the safe auxiliary sample and a three-observation adjacent validation set with its own purge. Minimum sizes are 8 preliminary training, 3 validation, 12 final training and 3 evaluation observations. All RCF folds must pass. Forward CF can omit early blocks; matched-date comparisons are retained.</p>',
    '<p>Main controls: one lag of GDP growth, loan-stock growth, borrowing-spread change, inflation, sovereign-spread change, Euribor change and capital-ratio change, plus quarter indicators. K=4; K=6 and two lags are sensitivities. Training-only scaling and 100 relative penalties are used. Goldilocks S=3 minimizes the sum of min-max-normalised local mean RMSE and population variance, then chooses the minimum RMSE in that window. Each horizon reuses its safe-sample h=0 calibration, then refits the horizon-specific outcome.</p>',
    '<p>Reported changes run from t−1 to t+h: 100 log level differences for GDP and loan stocks; basis-point spread differences; or cumulative financial transactions as a percentage of pre-origin loan stock. All coefficients are multiplied by 0.5, representing a 50 bp ratio change. Bartlett/Newey-West inference uses actual quarter distances and bandwidth min(h+1,24). Intervals are normal, pointwise 95%, with n/(n−1) for DML and residual degrees of freedom for OLS. They are not simultaneous bands.</p>',
    '<p>The smaller Greek control set, relative penalty grid, explicit purging and pooled main aggregation differ from the Italian paper. This project also uses a new PLR simulation rather than its p=100 SVAR. The differences are documented in SPECIFICATION.md and its data-only amendment.</p>',
    '<h2>Main estimates</h2>',embed_figure('main_irfs','Associations with +50 bp in the Tier 1 ratio. Shading shows approximate pointwise intervals. Missing DML horizons are infeasible under the fixed sample rules.'),table_html(main[,displayed]),
    '<h2>Robustness and interpretation</h2>',embed_figure('gdp_robustness','GDP specification comparisons. Extreme estimates are retained. Forward CF has fewer evaluation dates; random CF is deliberately unpurged.'),
    table_html(e[e$outcome=='gdp' & e$horizon==2 & !grepl('omit_',e$method),displayed]),
    '<p>The extreme post-2017 estimate accompanies poor nuisance predictions and should not be interpreted as a credible policy effect. Changing the sample changes both economic regimes and the fitted nuisance models. Excluding a crisis period is not a clean experiment isolating that crisis.</p>',
    '<h3>Pre-treatment placebo</h3>',table_html(e[e$outcome=='gdp_placebo',displayed]),
    '<p>The placebo relates GDP growth at t−1 to the capital-ratio change at t, with controls starting at t−2. Its non-zero association can reflect responses to earlier conditions, anticipation or misspecification. It does not distinguish those explanations; it weakens the interpretation of a one-directional causal effect.</p>',
    embed_figure('nuisance_predictions','Observed capital-ratio changes versus held-out predictions in the main h=0 GDP model. Large prediction errors reveal extrapolation risk.'),
    table_html(diag),paste0('<p>At h=0, treatment prediction R² is ',f(dg$treatment_oos_r2),' and the largest observation supplies ',f(100*dg$largest_score_share),'% of squared influence. Negative R² is relative to a constant evaluation-sample mean used solely as a diagnostic benchmark.</p>'),
    '<details><summary>Year omission, long horizons and numerator/denominator channels</summary>',
    table_html(e[grepl('omit_',e$method)|grepl('contribution',e$outcome)|e$horizon>4,displayed]),'</details>',
    '<h2>Monte Carlo comparison</h2>',paste0('<p>',run$replications,' replications at each of n=40 and n=200, common datasets across methods. This stationary linear PLR has p=10, true coefficient 0.5, covariate AR persistence 0.5 and independent treatment/outcome innovation AR persistence 0.3, after 300 burn-in observations. The oracle knows the nuisance functions. Bias, RMSE and coverage are computed from successful fits; all attempt counts are shown.</p>'),
    embed_figure('simulation_comparison','Error bars represent Monte Carlo uncertainty (±1.96 MC standard errors). Dashed lines show zero bias and 95% nominal coverage.'),table_html(s),
    '<p>All estimated methods under-cover in this diagnostic, and even the oracle falls short of 95%. The fixed horizon-zero bandwidth is one possible contributor; estimated nuisances add uncertainty. This experiment does not isolate each cause, justify corrected Greek intervals, or establish Goldilocks dominance over RMSE.</p>',
    embed_figure('sample_efficiency','Sample efficiency is the share of observations used for evaluation, not the total number ever used in nuisance training. Forward CF sacrifices early evaluation observations.'),
    '<h2>Validation and reproduction</h2>',paste0('<p>',sum(tests$passed),' of ',nrow(tests),' automated tests passed. ',sum(official$status=='pass'),' of ',nrow(official),' official-data identity checks passed their rounding tolerances. Maximum absolute discrepancies are below. The Greek IRFs have no published Greek target; replication_check.csv marks them as not comparable, rather than using Italian estimates as validation targets.</p>'),
    table_html(mx,6),'<details><summary>Automated test results</summary>',table_html(tests),'</details>',
    '<h3>Independent clean-session rerun</h3>',repro,
    '<details><summary>All infeasible or failed cells</summary>',table_html(e[e$status!='ok',displayed]),'</details>',
    '<p>Frozen data URLs, retrieval dates and checksums are in data/raw_manifest.csv. Package versions are pinned in renv.lock. Input fingerprints, session information, selected penalties, seeds and fold sizes are in results/. The HTML embeds its figures and works offline.</p>',
    '<pre>source("scripts/bootstrap.R")\nsource("scripts/run_all.R")</pre><p>Run from the greece_dml directory, or use <code>Rscript --vanilla scripts/run_all.R</code>. Default: 500 replications per sample size. The README contains the exact Windows command. To reproduce the verification, run <code>Rscript --vanilla scripts/verify_reproducibility.R</code>.</p>',
    '<footer>Ciganovic, D’Amario and Tancioni (2026), <a href="https://doi.org/10.1093/ectj/utag019">The Econometrics Journal, utag019</a>; <a href="https://arxiv.org/abs/2603.10999v2">arXiv v2</a>; <a href="https://doi.org/10.5281/zenodo.21030557">official replication archive</a>. Greek data: <a href="https://data.ecb.europa.eu/">ECB Data Portal</a> and <a href="https://ec.europa.eu/eurostat/databrowser/view/namq_10_gdp/default/table?lang=en">Eurostat</a>. Sources, versions and series keys are in the README and data audit. Presentation inspired by the <a href="https://www.ecb.europa.eu/press/research-publications/resbull/html/index.en.html">ECB Research Bulletin</a>. Independent work; no ECB endorsement.</footer></main></body></html>')
  writeLines(html,'report.html',useBytes=TRUE)
}
