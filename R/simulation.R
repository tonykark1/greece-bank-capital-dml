# New diagnostic PLR DGP; this is explicitly not the paper's recursive SVAR.
# Structural theta=0.5, all confounders included. X and errors are stationary AR(1).
simulate_plr <- function(n=200L,seed=1L,p=10L) {
  set.seed(seed); burn <- 300L; total <- n+burn
  X <- matrix(0,total,p); e <- v <- numeric(total)
  innovations <- matrix(rnorm(total*(p+2)),total,p+2)
  for(t in 2:total) {
    X[t,] <- .5*X[t-1,]+innovations[t,seq_len(p)]
    v[t] <- .3*v[t-1]+innovations[t,p+1]
    e[t] <- .3*e[t-1]+innovations[t,p+2]
  }
  ix <- (burn+1):total; X <- X[ix,,drop=FALSE]; v<-v[ix];e<-e[ix]
  d <- .6*X[,1]+.3*X[,2]+v
  y <- .5*d+.6*X[,1]-.4*X[,3]+e
  list(X=X,y=y,y0=y,d=d,q=seq_len(n),low=seq_len(n),high=seq_len(n),lags=0L,h=0L,
       oracle_u=.5*v+e,oracle_v=v)
}
simulation_methods <- list(rcf_gold=list(method='rcf'),rcf_rmse=list(method='rcf',metric='rmse'),
  blocked_gold=list(method='blocked'),forward_gold=list(method='forward'),
  nlo_gold=list(method='nlo',K=6L),random_unpurged=list(method='random'))
run_simulation <- function(B=200L,sizes=c(40L,200L),seed=731000L) {
  rows <- list(); begin <- proc.time()[3]
  for(n in sizes) for(b in seq_len(B)) {
    a <- simulate_plr(n,seed+n*10000L+b)
    for(method in names(simulation_methods)) {
      result <- tryCatch(do.call(estimate_dml,c(list(a=a),simulation_methods[[method]])),
        error=function(e)list(status='error',reason=conditionMessage(e)))
      good <- result$status=='ok'
      rows[[length(rows)+1L]] <- data.frame(n=n,replication=b,seed=seed+n*10000L+b,method=method,
        status=result$status,reason=result$reason,estimate=if(good)result$theta else NA_real_,
        se=if(good)result$se else NA_real_,used=if(good)result$n else NA_integer_)
    }
    z <- score_estimate(a$oracle_u,a$oracle_v,a$q,rep(1,n),1)
    rows[[length(rows)+1L]] <- data.frame(n=n,replication=b,seed=seed+n*10000L+b,method='oracle',
      status='ok',reason='',estimate=z$theta,se=z$se,used=n)
    if(b%%50==0) cat('Synthetic diagnostic: n=',n,' replication=',b,'/',B,'\n',sep='')
  }
  raw <- do.call(rbind,rows); raw$covered <- abs(raw$estimate-.5)<=qnorm(.975)*raw$se
  summary <- do.call(rbind,lapply(split(raw,list(raw$n,raw$method),drop=TRUE),function(g) {
    ok <- g$status=='ok'; z<-g[ok,]; count<-nrow(z)
    coverage<-if(count)mean(z$covered)else NA_real_
    data.frame(n=g$n[1],method=g$method[1],attempted=nrow(g),successful=count,
      bias=if(count)mean(z$estimate-.5)else NA_real_,
      bias_mcse=if(count>1)sd(z$estimate)/sqrt(count)else NA_real_,
      rmse=if(count)sqrt(mean((z$estimate-.5)^2))else NA_real_,
      coverage=coverage,coverage_mcse=if(count)sqrt(coverage*(1-coverage)/count)else NA_real_,
      sample_efficiency=if(count)mean(z$used/z$n)else NA_real_)
  }))
  write.csv(raw,'results/simulation_draws.csv',row.names=FALSE)
  write.csv(summary,'results/simulation_summary.csv',row.names=FALSE)
  write.csv(data.frame(replications=B,sizes=paste(sizes,collapse=';'),elapsed_seconds=proc.time()[3]-begin,
    dgp='new stationary linear PLR, theta=.5, p=10; X AR=.5, errors AR=.3; burn=300',seed_base=seed),
    'results/simulation_run.csv',row.names=FALSE)
  summary
}
