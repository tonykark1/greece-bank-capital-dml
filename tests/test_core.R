test_results <- list()
check <- function(name,expr) {
  elapsed <- system.time(result<-tryCatch({force(expr);TRUE},error=function(e)conditionMessage(e)))[3]
  test_results[[length(test_results)+1L]] <<- data.frame(test=name,passed=isTRUE(result),
    detail=if(isTRUE(result))'passed'else as.character(result),seconds=elapsed)
  if(!isTRUE(result)) stop(name,': ',result)
}
check('calendar lags retain missing quarters',{
  stopifnot(identical(lag_q(c(10,30,40),c(1,3,4)),c(NA_real_,NA_real_,30)))
})
check('quarter mapping preserves year transition',{
  stopifnot(quarter_id('2020-Q1')-quarter_id('2019-Q4')==1,
    quarter_id('2020-03')==quarter_id('2020-Q1'))
})
check('fold partition and balance',{
  a<-simulate_plr(203,19); f<-make_folds(a,6)
  stopifnot(identical(sort(unlist(lapply(f,`[[`,'main'))),1:203),
    diff(range(lengths(lapply(f,`[[`,'main'))))<=1)
})
check('outer information windows and inner validation are disjoint',{
  a<-simulate_plr(200,2); a$low<-a$q-2; a$high<-a$q+4
  for(method in c('rcf','blocked','forward','nlo')) for(f in make_folds(a,6,method)) {
    stopifnot(!any(overlaps(f$aux,f$main,a$low,a$high)),
      !any(overlaps(f$pre,f$val,a$low,a$q)))
  }
})
check('forward uses only earlier complete information',{
  a<-simulate_plr(200,4); a$low<-a$q-2;a$high<-a$q+4
  for(f in make_folds(a,4,'forward')) if(length(f$aux))
    stopifnot(max(a$high[f$aux])<min(a$low[f$main]))
})
check('reverse side preserves original lagged features',{
  a<-simulate_plr(200,11); f<-make_folds(a)[[1]]
  stopifnot(all(diff(a$q[f$aux])<0),all(diff(a$q[f$val])<0))
})
check('held-out outcome and treatment cannot change nuisance predictions',{
  a<-simulate_plr(80,37);f<-make_folds(a)[[2]];z<-fit_fold(a,f)
  b<-a;b$y[f$main]<-1e5;b$y0[f$main]<-2e5;b$d[f$main]<-3e5
  zz<-fit_fold(b,f)
  stopifnot(identical(z$py,zz$py),identical(z$pd,zz$pd),identical(z$profiles,zz$profiles))
})
check('fold scaling ignores all held-out predictor values', {
  a <- simulate_plr(80,37); f <- make_folds(a)[[2]]
  for(pair in list(list(f$pre,f$val),list(f$aux,f$main))) {
    train <- pair[[1]]; test <- pair[[2]]
    b <- a$X; b[test,] <- 1e5
    x <- lasso_design(a$X,train,test); changed <- lasso_design(b,train,test)
    stopifnot(identical(x$Z[train,],changed$Z[train,]),
      identical(fit_path(x,a$d,.1),lasso_path(a$X,a$d,train,test,.1)))
  }
})
check('Goldilocks local criterion and deterministic tie rule',{
  stopifnot(goldilocks(c(9,9,1,1,1,9))==3,goldilocks(rep(1,100))==1)
})
check('orthogonal score has second-order nuisance perturbation',{
  z<-expand.grid(x=c(-1,1),v=c(-1,1),e=c(-1,1)); theta<-.5
  target<-function(delta) {v<-z$v-delta*z$x;u<-theta*z$v+z$e-delta*z$x;sum(v*u)/sum(v*v)}
  stopifnot(abs(target(0)-theta)<1e-12,
    abs(target(.01)-theta)<.26*abs(target(.02)-theta))
})
check('HAC agrees with independently assembled Bartlett matrix',{
  q<-c(1,2,5,6,7);z<-c(2,1,-1,3,-2);m<-3;dist<-abs(outer(q,q,'-'))
  W<-pmax(1-dist/(m+1),0);e<-z-mean(z)
  expected<-sqrt(drop(t(e)%*%W%*%e)/length(q)^2*length(q)/(length(q)-1))
  stopifnot(abs(hac_mean(z,q,m)-expected)<1e-12,
    abs(hac_mean(z,q,m)-hac_mean(z,seq_along(q),m))>1e-5)
})
check('pooled and fold scores solve their normal equations',{
  u<-c(1,3,2,4);v<-c(1,2,1,3);q<-1:4
  z<-score_estimate(u,v,q,c(1,1,2,2),1)
  zz<-score_estimate(u,v,q,c(1,1,2,2),1,'fold')
  stopifnot(abs(sum(v*(u-z$theta*v)))<1e-12,
    abs(zz$theta-mean(c(7/5,14/10)))<1e-12)
})
check('seeded simulation and full estimate reproduce',{
  a<-simulate_plr(80,826);b<-simulate_plr(80,826);c<-simulate_plr(80,827)
  stopifnot(identical(a,b),!identical(a,c),identical(estimate_dml(a),estimate_dml(b)))
})
check('published capital ratio matches independently observed levels',{
  stopifnot(max(abs(d$ratio_identity_error),na.rm=TRUE)<.0051)
  reconstructed <- d$capital_contribution+d$rwa_contribution
  true_change <- 100*d$capital/d$rwa-lag_q(100*d$capital/d$rwa,d$q)
  stopifnot(max(abs(reconstructed-true_change),na.rm=TRUE)<1e-10)
})
check('COVID exclusion removes whole information windows',{
  excluded<-2020*4+0:7;a<-make_lp(d,'gdp',2,exclude=excluded)
  stopifnot(!any(vapply(seq_along(a$q),function(i)any(excluded>=a$low[i]&excluded<=a$high[i]),logical(1))))
})
check('infeasible folds are reported, never silently skipped in RCF',{
  a<-simulate_plr(20,3);z<-estimate_dml(a);stopifnot(z$status=='infeasible',!is.null(z$reason))
})
write.csv(do.call(rbind,test_results),'results/tests.csv',row.names=FALSE)
cat(length(test_results),'automated tests passed\n')
