# Greek adaptation: deterministic calendar folds, conservative information-window
# purging, training-only scaling, horizon-zero tuning and orthogonal PLR scores.
goldilocks <- function(rmse,S=3L) {
  stopifnot(length(rmse)>=S,all(is.finite(rmse)))
  starts <- seq_len(length(rmse)-S+1L)
  means <- vapply(starts,function(i)mean(rmse[i:(i+S-1)]),numeric(1))
  vars <- vapply(starts,function(i)mean((rmse[i:(i+S-1)]-means[i])^2),numeric(1))
  norm <- function(z) if(diff(range(z))>1e-10) (z-min(z))/diff(range(z)) else rep(0,length(z))
  best <- which.min(norm(means)+norm(vars)); ix <- best:(best+S-1L)
  ix[which.min(rmse[ix])]
}
overlaps <- function(candidate,main,low,high,extra=0L) {
  vapply(candidate,function(i) any(low[i]<=high[main]+extra & high[i]>=low[main]-extra),logical(1))
}
make_folds <- function(a,K=4L,method='rcf',extra=0L,seed=1947L) {
  n <- length(a$q); stopifnot(n>=K*3,!anyDuplicated(a$q),all(diff(a$q)>0))
  block <- floor((seq_len(n)-1)*K/n)+1L
  if(method=='random') {set.seed(seed); block <- sample(block)}
  folds <- vector('list',K)
  for(k in seq_len(K)) {
    main <- which(block==k)
    if(method=='rcf') {
      left <- which(a$q<min(a$q[main])); right <- which(a$q>max(a$q[main]))
      aux <- if(length(left)>=length(right)) left else rev(right)
    } else if(method=='forward') aux <- which(a$q<min(a$q[main]))
    else if(method=='nlo') aux <- which(abs(block-k)>1L)
    else aux <- which(block!=k)
    # Random CF is an explicitly unpurged diagnostic benchmark only.
    if(method!='random' && length(aux)) aux <- aux[!overlaps(aux,main,a$low,a$high,extra)]
    if(method %in% c('blocked','nlo')) {
      # Hold out nearest auxiliary observations, deterministic distance tie-break.
      distance <- vapply(aux,function(i)min(abs(a$q[i]-a$q[main])),numeric(1))
      aux <- aux[order(-distance,a$q[aux])]
    }
    val <- tail(aux,3L); pre <- setdiff(aux,val)
    if(method!='random' && length(pre)) pre <- pre[!overlaps(pre,val,a$low,a$q,extra)]
    reason <- if(length(main)<3) 'evaluation < 3' else if(length(aux)<12) 'final training < 12' else
      if(length(val)<3) 'validation < 3' else if(length(pre)<8) 'preliminary training < 8' else ''
    folds[[k]] <- list(k=k,main=main,aux=aux,pre=pre,val=val,reason=reason)
  }
  folds
}
# Separate the tuning and final designs. Each target shares only the
# training-specific predictor scaling, never its response or penalty maximum.
lasso_design <- function(X,train,test) {
  stopifnot(length(train)>=2,all(is.finite(X)),!any(train %in% test))
  center <- colMeans(X[train,,drop=FALSE])
  Z <- sweep(X,2,center,'-')
  scale <- sqrt(colMeans(Z[train,,drop=FALSE]^2)); scale[scale<1e-10] <- 1
  list(Z=sweep(Z,2,scale,'/'),train=train,test=test)
}
lasso_path <- function(X,y,train,test,fractions) {
  fit_path(lasso_design(X,train,test),y,fractions)
}
fit_path <- function(design,y,fractions) {
  Z <- design$Z; train <- design$train; test <- design$test
  stopifnot(all(is.finite(y[train])))
  ym <- mean(y[train]); ys <- sqrt(mean((y[train]-ym)^2))
  if(ys<1e-12) return(matrix(ym,length(test),length(fractions)))
  yz <- (y[train]-ym)/ys
  maximum <- max(abs(drop(crossprod(Z[train,,drop=FALSE],yz))))/length(train)
  maximum <- max(maximum,1e-8)
  # Fit the entire path even for a selected penalty to retain warm starts.
  path <- sort(unique(c(exp(seq(log(1e-4),0,length.out=100)),fractions)),decreasing=TRUE)
  fit <- glmnet::glmnet(Z[train,,drop=FALSE],yz,alpha=1,lambda=maximum*path,
    intercept=TRUE,standardize=FALSE,type.gaussian='naive',control=list(thresh=1e-7,maxit=1000000L))
  if(fit$jerr!=0) stop('Lasso convergence failure: ',fit$jerr)
  ym+ys*as.matrix(predict(fit,newx=Z[test,,drop=FALSE],s=maximum*fractions))
}
fit_fold <- function(a,f,metric='goldilocks') {
  fractions <- exp(seq(log(1e-4),0,length.out=100))
  chosen <- numeric(2); diagnostics <- vector('list',2)
  tuning <- lasso_design(a$X,f$pre,f$val)
  for(j in 1:2) {
    target <- if(j==1) a$y0 else a$d
    pred <- fit_path(tuning,target,fractions)
    rmse <- sqrt(colMeans((pred-target[f$val])^2))
    ix <- if(metric=='goldilocks') goldilocks(rmse) else which.min(rmse)
    chosen[j] <- fractions[ix]
    diagnostics[[j]] <- data.frame(fold=f$k,nuisance=c('outcome','treatment')[j],
      fraction=fractions,rmse=rmse,selected=seq_along(fractions)==ix)
  }
  final <- lasso_design(a$X,f$aux,f$main)
  py <- fit_path(final,a$y,chosen[1])[,1]
  pd <- fit_path(final,a$d,chosen[2])[,1]
  list(main=f$main,u=a$y[f$main]-py,v=a$d[f$main]-pd,
    profiles=do.call(rbind,diagnostics),py=py,pd=pd)
}
# Variance of a sample mean of influence values, using actual calendar lags.
# n/(n-1) is the only DML small-sample correction; no false df adjustment for Lasso.
hac_mean <- function(influence,q,bandwidth,df=length(q)-1L) {
  n <- length(q); stopifnot(n>1,df>0,!anyDuplicated(q),all(is.finite(influence)))
  e <- influence-mean(influence); total <- sum(e^2)
  if(bandwidth>0) for(lag in seq_len(bandwidth)) {
    j <- match(q-lag,q); ok <- !is.na(j)
    total <- total+2*(1-lag/(bandwidth+1))*sum(e[ok]*e[j[ok]])
  }
  sqrt(max(0,total)/n^2*n/df)
}
score_estimate <- function(u,v,q,fold,bandwidth,aggregation='pooled') {
  n <- length(u); stopifnot(n>2,mean(v^2)>1e-10)
  if(aggregation=='pooled') {
    theta <- sum(v*u)/sum(v^2); influence <- v*(u-theta*v)/mean(v^2)
  } else {
    groups <- split(seq_len(n),fold); slopes <- vapply(groups,function(i)sum(u[i]*v[i])/sum(v[i]^2),numeric(1))
    if(any(!is.finite(slopes))) stop('Degenerate fold treatment residuals')
    theta <- mean(slopes); influence <- numeric(n)
    for(k in seq_along(groups)) {
      i <- groups[[k]]
      influence[i] <- n/(length(groups)*length(i))*v[i]*(u[i]-slopes[k]*v[i])/mean(v[i]^2)
    }
  }
  list(theta=theta,se=hac_mean(influence,q,bandwidth),influence=influence,
    treatment_rms=sqrt(mean(v^2)),largest_score_share=max(influence^2)/sum(influence^2))
}
estimate_dml <- function(a,K=4L,method='rcf',metric='goldilocks',extra=0L,
                         aggregation='pooled',bandwidth=min(a$h+1L,24L),evaluation=NULL) {
  folds <- make_folds(a,K,method,extra)
  ok <- vapply(folds,function(f)f$reason=='',logical(1))
  audit <- do.call(rbind,lapply(folds,function(f) data.frame(fold=f$k,
    main_n=length(f$main),aux_n=length(f$aux),pre_n=length(f$pre),val_n=length(f$val),reason=f$reason)))
  if((method!='forward' && !all(ok)) || sum(ok)<1L) {
    return(list(status='infeasible',reason=paste(unique(audit$reason[audit$reason!='']),collapse='; '),audit=audit))
  }
  u <- v <- rep(NA_real_,length(a$q)); block <- rep(NA_integer_,length(a$q)); profiles <- list()
  for(f in folds[ok]) {
    z <- fit_fold(a,f,metric); u[f$main] <- z$u; v[f$main] <- z$v; block[f$main] <- f$k
    profiles[[length(profiles)+1L]] <- z$profiles
  }
  keep <- which(is.finite(u)&is.finite(v))
  if(!is.null(evaluation)) keep <- keep[a$q[keep] %in% evaluation]
  if(length(keep)<4) return(list(status='infeasible',reason='matched evaluation < 4',audit=audit))
  result <- score_estimate(u[keep],v[keep],a$q[keep],block[keep],bandwidth,aggregation)
  c(list(status='ok',reason='',n=length(keep),available=length(a$q),q=a$q[keep],
    audit=audit,profiles=do.call(rbind,profiles),u=u[keep],v=v[keep],fold=block[keep]),result)
}
estimate_ols <- function(a,bandwidth=min(a$h+1L,24L),evaluation=NULL) {
  keep <- if(is.null(evaluation)) seq_along(a$q) else which(a$q %in% evaluation)
  X <- cbind(1,a$d[keep],a$X[keep,,drop=FALSE]); y <- a$y[keep]; n <- length(y)
  qrX <- qr(X)
  if(qrX$rank<ncol(X) || n-ncol(X)<5) return(list(status='infeasible',reason='OLS rank or residual df < 5'))
  beta <- qr.coef(qrX,y); residual <- y-drop(X%*%beta)
  bread <- solve(crossprod(X)/n)
  influence <- drop(X%*%bread[,2])*residual
  list(status='ok',reason='',theta=beta[2],se=hac_mean(influence,a$q[keep],bandwidth,n-ncol(X)),
    n=n,available=length(a$q),q=a$q[keep],influence=influence,
    treatment_rms=NA_real_,largest_score_share=max(influence^2)/sum(influence^2))
}
