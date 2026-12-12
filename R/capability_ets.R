# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.d_estimate_ets <- function(y,h,error,trend,seasonal,m,damped,bounds,maxiter,state_history=FALSE) {
  has_trend <- !is.null(trend)
  has_season <- !is.null(seasonal)
  multiple <- "mul" %in% c(error,trend,seasonal)
  .scm_require(error %in% c("add","mul") && (!has_trend || trend %in% c("add","mul")) &&
                 (!has_season || seasonal %in% c("add","mul")))
  .scm_require(is.logical(damped) && length(damped)==1L && !is.na(damped) && (!damped || has_trend))
  .scm_require(!multiple || all(y>0))
  .scm_require(!has_season || (!is.null(m) && .d_integer(m)>=2L && length(y)>=2*m))
  m <- if (has_season) as.integer(m) else 1L
  level <- if (has_season) mean(y[seq_len(m)]) else y[1L]
  additive_trend <- identical(trend,"add")
  additive_season <- identical(seasonal,"add")
  initial <- c(smoothing_level=.1)
  if (has_trend) initial <- c(initial,smoothing_trend=.1)
  if (has_season) initial <- c(initial,smoothing_seasonal=.1)
  if (damped) initial <- c(initial,damping_trend=.94)
  slope <- if (has_season) (mean(y[m+seq_len(m)])-level)/m else (y[min(2L,length(y))]-level)
  if (has_season) {
    states <- if (additive_season) y[seq_len(m)]-level else y[seq_len(m)]/level
    # Anchor the first seasonal factor so that level and season are identifiable.
    level <- if (additive_season) level+states[1L] else level*states[1L]
    states <- if (additive_season) states-states[1L] else states/states[1L]
    season_ids <- paste0("initial_seasonal.",seq_len(m)-1L)
  } else season_ids <- character()
  initial <- c(initial,initial_level=level)
  if (has_trend) initial <- c(initial,initial_trend=if(additive_trend) slope else exp(slope/max(level,1e-8)))
  if (has_season) initial <- c(initial,stats::setNames(rev(states),season_ids))
  lo <- hi <- initial
  lo[] <- -Inf
  hi[] <- Inf
  smooth <- startsWith(names(initial),"smoothing_")
  lo[smooth] <- 1e-4
  hi[smooth] <- 1-1e-4
  if (damped) {lo["damping_trend"] <- .8; hi["damping_trend"] <- .98}
  if (identical(trend,"mul")) lo["initial_trend"] <- 1e-8
  if (identical(seasonal,"mul")) lo[season_ids] <- 1e-8
  if (multiple) lo["initial_level"] <- 1e-8
  if (has_season) {
    anchor <- utils::tail(season_ids,1L)
    lo[anchor] <- hi[anchor] <- if(additive_season) 0 else 1
  }
  .scm_require(is.null(bounds) || (is.list(bounds) && !anyDuplicated(names(bounds)) &&
                 all(names(bounds) %in% names(initial))))
  for (id in names(bounds)) {
    pair <- bounds[[id]]
    .scm_require(length(pair)==2L)
    if (!is.null(pair[[1L]])) lo[id] <- .scm_num(pair[[1L]])
    if (!is.null(pair[[2L]])) hi[id] <- .scm_num(pair[[2L]])
  }
  .scm_require(all(lo<=hi))
  initial[] <- pmax(lo,pmin(hi,initial))
  free <- lo<hi
  trend_ratio <- !("smoothing_trend" %in% names(bounds))
  season_ratio <- !("smoothing_seasonal" %in% names(bounds))
  unpack <- function(par) {
    p <- initial
    p[free] <- par
    alpha <- p[["smoothing_level"]]
    if (has_trend && trend_ratio) p["smoothing_trend"] <- p["smoothing_trend"]*alpha
    if (has_season && season_ratio) p["smoothing_seasonal"] <- p["smoothing_seasonal"]*(1-alpha)
    p
  }
  simulate <- function(p,horizon,trace=FALSE) {
    a <- p[["smoothing_level"]]
    if (a<=0 || a>=1) return(NULL)
    beta <- if(has_trend) p[["smoothing_trend"]]/a else 0
    gamma <- if(has_season) p[["smoothing_seasonal"]]/(1-a) else 0
    phi <- if (damped) p[["damping_trend"]] else 1
    level <- p[["initial_level"]]
    slope <- if(has_trend) p[["initial_trend"]] else 0
    season <- if(has_season) rev(p[season_ids]) else 0
    pred <- numeric(length(y)+horizon)
    history <- if(trace) vector("list",length(y))
    for (i in seq_along(pred)) {
      j <- (i-1L) %% m + 1L
      oldseason <- season[j]
      if (has_trend && !additive_trend && (slope<=0 || level<=0)) return(NULL)
      change <- if (has_trend && !additive_trend) slope^phi else slope*phi
      base <- if (has_trend && !additive_trend) level*change else level+change
      pred[i] <- if(has_season && !additive_season) base*oldseason else base+oldseason
      if (!is.finite(pred[i]) || (error=="mul" && pred[i]<=0)) return(NULL)
      if (i<=length(y)) {
        if (has_season && !additive_season && oldseason<=0) return(NULL)
        obs <- if(has_season && !additive_season) y[i]/oldseason else y[i]-oldseason
        newlevel <- base+a*(obs-base)
        if (!is.finite(newlevel) || (multiple && newlevel<=0)) return(NULL)
        if (has_trend) {
          increment <- if(additive_trend) newlevel-level else newlevel/level
          slope <- change+beta*(increment-change)
        }
        if (has_season) {
          observed_season <- if(additive_season) y[i]-newlevel else y[i]/newlevel
          season[j] <- oldseason+gamma*(observed_season-oldseason)
        }
        level <- newlevel
        if(trace) {
          e <- y[i]-pred[i]
          history[[i]] <- list(period=i,fitted=unname(pred[i]),innovation=unname(if(error=="mul") e/pred[i] else e),
                               level=unname(level))
          if(has_trend) history[[i]]$trend <- unname(slope)
          if(has_season) history[[i]]$seasonal <- unname(season[j])
        }
      } else {
        level <- base
        slope <- change
      }
    }
    if(trace) list(pred=pred,history=history) else pred
  }
  n <- length(y)
  objective <- function(v) {
    fitted <- simulate(unpack(v),0L)
    if (is.null(fitted)) return(1e80)
    residual <- y-fitted
    jacobian <- 0
    if (error=="mul") {
      residual <- residual/fitted
      jacobian <- sum(log(fitted))
    }
    loss <- n/2*log(max(mean(residual^2),1e-30))+jacobian
    if (is.finite(loss)) loss else 1e80
  }
  if (any(free)) {
    fit <- tryCatch(stats::optim(initial[free],objective,method="L-BFGS-B",lower=lo[free],upper=hi[free],
                             control=list(maxit=maxiter,ndeps=rep(1e-5,sum(free)))),error=function(e) NULL)
    if (is.null(fit) || fit$convergence!=0L || fit$value>=1e79)
      return(list(status="NOT_CONVERGED",code="ERR_ETS_CONVERGENCE",converged=FALSE,iteration_limit=maxiter))
    p <- unpack(fit$par)
  } else p <- unpack(numeric())
  simulated <- simulate(p,h,state_history)
  pred <- if(state_history) simulated$pred else simulated
  if (is.null(pred)) return(list(status="NOT_CONVERGED",code="ERR_ETS_CONVERGENCE",converged=FALSE,iteration_limit=maxiter))
  residual <- y-pred[seq_len(n)]
  if (error=="mul") residual <- residual/pred[seq_len(n)]
  out <- list(forecast=.d_real(pred[n+seq_len(h)]), parameters=as.list(p),sse=sum(residual^2),converged=TRUE)
  if(state_history) out$state_history <- simulated$history
  out
}

.d_select_ets <- function(series,cutoff,h,selection,steps,confidence,score_holdout,state_history) {
  .scm_require(setequal(names(selection),c("fit_cutoff","metric","candidates")),"ERR_ETS_SELECTION")
  end <- .p_day(selection$fit_cutoff)
  metric <- selection$metric
  .scm_require(end>0 && end<cutoff && metric %in% c("mae","mse"),"ERR_ETS_SELECTION")
  candidates <- .p_named(selection$candidates)
  .scm_require(length(candidates)>0,"ERR_ETS_SELECTION")
  allowed <- c("alpha","initial_level","error","trend","seasonal","seasonal_periods","damped_trend",
               "bounds","initial_trend","beta","damping_parameter")
  actual <- .d_series(series[seq.int(end+1L,cutoff)],nonnegative=FALSE)
  best <- NULL
  lowest <- Inf
  scores <- list()
  for(key in .p_sort(names(candidates))) {
    row <- candidates[[key]]
    .scm_require(setequal(names(row),c("id","model")) && is.list(row$model) &&
                 all(names(row$model) %in% allowed),"ERR_ETS_SELECTION")
    fit <- do.call(demand_fit_ets,c(list(series=series[seq_len(end)],training_cutoff=end,horizon=cutoff-end,maxiter=steps),row$model))
    if(fit$status!="OK") {
      scores[[key]] <- list(status=fit$status,code=fit$value$code)
      next
    }
    delta <- abs(vapply(fit$value$forecast,.scm_num,0)-actual)
    score <- mean(if(metric=="mae") delta else delta^2)
    .scm_require(is.finite(score),"ERR_NUMERIC_RANGE")
    scores[[key]] <- list(status="OK",score=score)
    if(score<lowest) {best <- key; lowest <- score}
  }
  audit <- list(metric=metric,fit_cutoff=end,validation_end=cutoff,candidates=scores)
  if(is.null(best)) return(list(status="UNDETERMINED",code="ERR_NO_ELIGIBLE_ETS_MODEL",selection=audit))
  audit$selected <- best
  fit <- do.call(demand_fit_ets,c(list(series=series,training_cutoff=cutoff,horizon=h,maxiter=steps,confidence=confidence,
                                       score_holdout=score_holdout,state_history=state_history),candidates[[best]]$model))
  c(fit$value,list(status=fit$status,selection=audit))
}
