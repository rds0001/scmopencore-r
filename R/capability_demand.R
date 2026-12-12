# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.d_series <- function(series, missing = FALSE, nonnegative = TRUE) {
  unname(vapply(series, function(x) {
    if (missing && (is.null(x) || (length(x) == 1L && is.atomic(x) && is.na(x)))) return(NA_real_)
    if (nonnegative) .scm_nonnegative(x) else .scm_num(x)
  }, 0))
}
.d_real <- function(x) as.list(unname(as.numeric(x)))
.d_fmt <- function(x) as.list(unname(vapply(x, .scm_text, "")))
.d_prob <- function(x) {
  x <- .scm_num(x)
  .scm_require(x >= 0 && x <= 1)
  x
}
.d_integer <- function(x) {
  .scm_require(is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 &&
                 x == floor(x) && x < .Machine$integer.max)
  as.integer(x)
}
.d_mat <- function(x) {
  if (is.matrix(x)) {
    .scm_require(is.numeric(x) && all(is.finite(x)))
    return(x)
  }
  .scm_require(is.list(x) && length(x) > 0L)
  rows <- lapply(x, function(row) unname(vapply(row, .scm_num, 0)))
  .scm_require(length(rows[[1L]]) && length(unique(lengths(rows))) == 1L)
  do.call(rbind, unname(rows))
}

demand_segment <- function(history, unit_values, abc_thresholds, criticality, variability_policy=NULL, intermittency_policy=NULL, value_breakdown=FALSE) {
  .scm_calculate("demand.segment", as.list(environment()), {
    .scm_require(.ec_bool(value_breakdown))
    ids <- .p_sort(names(history))
    .scm_require(setequal(ids, names(unit_values)) && all(names(criticality) %in% ids))
    thresholds <- vapply(abc_thresholds, .d_prob, 0)
    .scm_require(length(thresholds) == 2L && thresholds[1] < thresholds[2] && thresholds[1] > 0 && thresholds[2] < 1)
    if (!is.null(variability_policy)) {
      .scm_require(setequal(names(variability_policy),c("x_max","y_max")),"ERR_SEGMENT_POLICY")
      x_max <- .scm_nonnegative(variability_policy$x_max)
      y_max <- .scm_nonnegative(variability_policy$y_max)
      .scm_require(x_max<y_max,"ERR_SEGMENT_POLICY")
    }
    if (!is.null(intermittency_policy)) {
      .scm_require(setequal(names(intermittency_policy),c("adi_cutoff","cv2_cutoff")),"ERR_SEGMENT_POLICY")
      adi_cut <- .q_nonnegative(intermittency_policy$adi_cutoff)
      cv2_cut <- .q_nonnegative(intermittency_policy$cv2_cutoff)
      .scm_require(adi_cut[1]>=adi_cut[2] && cv2_cut[1]>0,"ERR_SEGMENT_POLICY")
    }
    sums <- stats::setNames(numeric(length(ids)), ids)
    items <- list()
    for (id in ids) {
      obs <- numeric()
      missing <- censored <- 0L
      project_qty <- 0
      projects <- character()
      for (r in history[[id]]) {
        project <- if (is.list(r) && "project_id" %in% names(r)) .p_id(r$project_id)
        if (!is.null(project)) projects <- union(projects,project)
        if (is.list(r) && "stockout" %in% names(r)) .scm_require(is.logical(r$stockout) && length(r$stockout) == 1L && !is.na(r$stockout))
        if (is.list(r) && isTRUE(r$stockout)) {
          censored <- censored + 1L
          next
        }
        quantity <- if (is.list(r)) r$qty else r
        if (is.null(quantity) || (length(quantity) == 1L && is.na(quantity))) {
          missing <- missing + 1L
        } else {
          amount <- .scm_nonnegative(quantity)
          obs <- c(obs,amount)
          if (!is.null(project)) project_qty <- project_qty+amount
        }
      }
      sums[id] <- sum(obs) * .scm_nonnegative(unit_values[[id]])
      mu <- mean(obs)
      positive <- sum(obs > 0)
      items[[id]] <- list(value = .scm_text(sums[id]), abc = NULL,
        mean = if (length(obs)) .scm_text(mu), cv = if (length(obs) && mu > 0) .scm_text(sqrt(mean((obs-mu)^2))/mu),
        adi = if (positive > 0) .scm_text(length(obs)/positive), criticality = criticality[[id]],
        observed = length(obs), censored = censored, missing = missing)
      if (!is.null(variability_policy)) {
        cv <- if(length(obs) && mu>0) sqrt(mean((obs-mu)^2))/mu
        items[[id]]["variability_class"] <- list(if(length(cv)) {
          if(cv<=x_max) "X" else if(cv<=y_max) "Y" else "Z"
        })
      }
      if (!is.null(intermittency_policy)) {
        cv2 <- label <- NULL
        if(positive) {
          sizes <- lapply(obs[obs>0],.q)
          total <- Reduce(.q_plus,sizes)
          squares <- Reduce(.q_plus,lapply(sizes,function(q) .q_mul(q,q)))
          ratio <- .q_div(.q_mul(.q(positive),squares),.q_mul(total,total))
          pos_cv2 <- .q_plus(ratio,.q(1),-1)
          cv2 <- .q_text(pos_cv2)
          spaced <- .q_cmp(.q(length(obs)),.q_mul(adi_cut,.q(positive)))>=0
          varied <- .q_cmp(pos_cv2,cv2_cut)>=0
          label <- if(varied) {if(spaced) "lumpy" else "erratic"} else {if(spaced) "intermittent" else "smooth"}
        }
        items[[id]][c("positive_size_cv2","intermittency_class")] <- list(cv2,label)
      }
      if (length(projects)) {
        value <- project_qty*.scm_nonnegative(unit_values[[id]])
        items[[id]]$project_demand <- list(quantity=.scm_text(project_qty),value=.scm_text(value),
                        recurring_value=.scm_text(unname(sums[id]-value)),recurring_mean=if(length(obs)) .scm_text((sum(obs)-project_qty)/length(obs)),
                        projects=as.list(.p_sort(projects)))
      }
    }
    total <- sum(sums)
    before <- 0
    for (id in ids[order(-sums[ids], ids, method = "radix")]) {
      items[[id]]["abc"] <- list(if (!total || !items[[id]]$observed) NULL else if (before/total < thresholds[1]) "A" else
                                   if (before/total < thresholds[2]) "B" else "C")
      before <- before + sums[id]
      if (value_breakdown) {
        items[[id]][c("value_share","cumulative_value_share")] <- list(
          if (total) .scm_text(sums[id]/total), if (total) .scm_text(before/total))
      }
    }
    result <- list(items = items)
    if (value_breakdown) result$portfolio_value <- .scm_text(total)
    result
  })
}

.d_baseline <- function(values, horizon, method, window, period, policy) {
  n <- length(values)
  .scm_require(n > 0L && method %in% c("last","seasonal_naive","moving_average") &&
                 policy %in% c("error", "skip_missing") && window > 0L && period > 0L)
  if (policy == "error") .scm_require(!anyNA(values))
  if (method == "seasonal_naive") {
    .scm_require(n >= period)
    return(vapply(seq_len(horizon), function(h) {
      idx <- n - period + ((h - 1L) %% period) + 1L
      past <- values[seq.int(idx, 1L, by = -period)]
      observed <- past[!is.na(past)]
      .scm_require(length(observed) > 0L)
      observed[1L]
    }, 0))
  }
  eligible <- if (method == "last") values else {
    .scm_require(n >= window)
    utils::tail(values, window)
  }
  eligible <- eligible[!is.na(eligible)]
  .scm_require(length(eligible) > 0L)
  rep(if (method == "last") utils::tail(eligible, 1) else mean(eligible), horizon)
}

.d_intervals <- function(series,point,method,seasonal_period,confidence,innovation_sd) {
  .scm_require(method %in% c("last","seasonal_naive") && !anyNA(series),"ERR_INTERVAL_PROFILE")
  level <- .d_prob(confidence)
  .scm_require(level>0 && level<1,"ERR_CONFIDENCE")
  period <- if(method=="last") 1L else seasonal_period
  df <- NULL
  if (is.null(innovation_sd)) {
    df <- length(series)-period
    .scm_require(df>0L,"ERR_INSUFFICIENT_INNOVATIONS")
    innovation_variance <- mean(diff(series,lag=period)^2)
    critical <- stats::qt((1+level)/2,df)
  } else {
    innovation_variance <- .scm_nonnegative(innovation_sd)^2
    critical <- stats::qnorm((1+level)/2)
  }
  variance <- innovation_variance*(1L+(seq_along(point)-1L)%/%period)
  width <- critical*sqrt(variance)
  .scm_require(all(is.finite(c(variance,point-width,point+width))),"ERR_INTERVAL_PRECISION")
  list(lower=.d_real(point-width),upper=.d_real(point+width),forecast_variance=.d_real(variance),
       innovation_variance=innovation_variance,degrees_of_freedom=df)
}

demand_forecast_baseline <- function(series, horizon, method = "last", window = 1L,
                                     seasonal_period = 1L, missing_policy = "error",
                                     confidence = NULL, innovation_sd = NULL, observation_periods = NULL, period_step = 1L, configuration=FALSE) {
  .scm_calculate("demand.forecast_baseline", as.list(environment()), {
    values <- .d_series(series, TRUE, FALSE)
    if (identical(method,"naive")) method <- "last"
    step <- .d_integer(period_step)
    .scm_require(.ec_bool(configuration))
    if(configuration && is.null(observation_periods)) observation_periods <- (seq_along(values)-1)*step
    .scm_require(step>0L && (!is.null(observation_periods) || step==1L),"ERR_IRREGULAR_GRID")
    if (!is.null(observation_periods)) {
      periods <- vapply(observation_periods,.d_integer,integer(1),USE.NAMES=FALSE)
      .scm_require(length(periods)==length(values) && all(diff(periods)==step),"ERR_IRREGULAR_GRID")
    }
    period <- .d_integer(seasonal_period)
    y <- .d_baseline(values, .d_integer(horizon), method,.d_integer(window), period, missing_policy)
    out <- list(forecast=.d_fmt(y))
    if (!is.null(observation_periods)) {
      n <- length(values)
      available <- which(!is.na(values))
      out$configuration <- list(method=method,horizon=horizon,window=window,seasonal_period=seasonal_period,
                                missing_policy=missing_policy,period_step=period_step,
                                confidence=confidence,innovation_sd=innovation_sd)
      out$target_periods <- as.list(periods[n]+as.double(step)*seq_along(y))
      out$used_periods <- lapply(seq_along(y),function(h) {
        ids <- switch(method, last=utils::tail(available,1L),
                      moving_average=available[available>n-window],
                      seasonal_naive=utils::tail(available[(available-1L) %% period == (n+h-1L) %% period],1L))
        as.list(periods[ids])
      })
    }
    if (is.null(confidence)) {
      .scm_require(is.null(innovation_sd),"ERR_INTERVAL_PROFILE")
      out
    } else c(out,.d_intervals(values,y,method,period,confidence,innovation_sd))
  })
}

demand_intermittent <- function(series, horizon, method, alpha, beta, initial_size,
                                initial_interval, initial_probability, discontinuation = NULL) {
  .scm_calculate("demand.intermittent", as.list(environment()), {
    .scm_require(method %in% c("croston","sba","tsb"))
    a <- .d_prob(alpha)
    b <- .d_prob(beta)
    .scm_require(a > 0 && b > 0)
    size <- .scm_nonnegative(initial_size)
    interval <- .scm_positive(initial_interval)
    prob <- .d_prob(initial_probability)
    elapsed <- 0L
    for (obs in .d_series(series, TRUE)) {
      if (is.na(obs)) next
      elapsed <- elapsed + 1L
      if (method == "tsb") prob <- prob + b * (as.integer(obs > 0) - prob)
      if (obs > 0) {
        size <- size + a*(obs-size)
        interval <- interval + b*(elapsed-interval)
        elapsed <- 0L
      }
    }
    predicted <- switch(method, croston = size/interval, sba = (1-b/2)*size/interval, tsb = prob*size)
    forecast <- rep(predicted,.d_integer(horizon))
    if (!is.null(discontinuation)) {
      .scm_require(setequal(names(discontinuation),c("effective_period","known_at")),"ERR_DISCONTINUATION")
      effective <- .d_integer(discontinuation$effective_period)
      known <- .d_integer(discontinuation$known_at)
      if (known<length(series)) forecast[length(series)+seq_along(forecast)-1L >= effective] <- 0
    }
    list(forecast = .d_fmt(forecast), size = .scm_text(size),
         interval = if (method != "tsb") .scm_text(interval),
         probability = if (method == "tsb") .scm_text(prob))
  })
}

demand_fit_ets <- function(series,training_cutoff,horizon,alpha=NULL,initial_level=NULL,error="add",
                           trend=NULL,seasonal=NULL,seasonal_periods=NULL,damped_trend=FALSE,
                           bounds=NULL,maxiter=1000L,confidence=NULL,initial_trend=NULL,beta=NULL,damping_parameter=NULL,
                           score_holdout=FALSE,state_history=FALSE,selection=NULL) {
  .scm_calculate("demand.fit_ets", as.list(environment()), (function() {
    cutoff <- .d_integer(training_cutoff)
    h <- .d_integer(horizon)
    .scm_require(is.logical(score_holdout) && length(score_holdout)==1L && !is.na(score_holdout))
    steps <- .d_integer(maxiter)
    .scm_require(cutoff >= 1L && cutoff <= length(series) && h>0L && steps>0L)
    .scm_require(.ec_bool(state_history))
    if(!is.null(selection)) {
      .scm_require(is.null(alpha) && is.null(initial_level) && identical(error,"add") && is.null(trend) &&
                   is.null(seasonal) && is.null(seasonal_periods) && !damped_trend && is.null(bounds) &&
                   is.null(initial_trend) && is.null(beta) && is.null(damping_parameter),"ERR_ETS_SELECTION")
      return(.d_select_ets(series,cutoff,h,selection,steps,confidence,score_holdout,state_history))
    }
    values <- .d_series(series[seq_len(cutoff)], nonnegative=FALSE)
    if (!is.null(confidence)) {
      .scm_require(identical(error,"add") && (is.null(trend) || identical(trend,"add")) &&
                   (is.null(seasonal) || identical(seasonal,"add")),"ERR_INTERVAL_PROFILE")
      confidence <- .scm_num(confidence)
      .scm_require(confidence>0 && confidence<1,"ERR_INTERVAL_PROFILE")
    }
    fixed_trend <- !is.null(alpha) && identical(trend,"add")
    .scm_require(is.logical(damped_trend) && length(damped_trend)==1L && !is.na(damped_trend))
    .scm_require(fixed_trend || (is.null(initial_trend) && is.null(beta) && is.null(damping_parameter)),"ERR_ETS_PROFILE")
    fit <- if (is.null(alpha)) {
      .scm_require(is.null(initial_level))
      .d_estimate_ets(values,h,error,trend,seasonal,seasonal_periods,damped_trend,bounds,steps,state_history)
    } else {
      .scm_require(identical(error,"add") && (is.null(trend) || fixed_trend) && is.null(seasonal) &&
                   (fixed_trend || !damped_trend) && is.null(bounds))
      level <- .scm_num(initial_level)
      a <- .d_prob(alpha)
      slope <- if(fixed_trend) .scm_num(initial_trend) else 0
      b <- if(fixed_trend) .d_prob(beta) else 0
      .scm_require(b<=a && (damped_trend || is.null(damping_parameter)),"ERR_ETS_PROFILE")
      phi <- if(damped_trend) .d_prob(damping_parameter) else 1
      sse <- 0
      history <- list()
      for (i in seq_along(values)) {
        obs <- values[i]
        prior <- level+phi*slope
        err <- obs-prior
        sse <- sse+err^2
        level <- prior+a*err
        slope <- phi*slope+b*err
        if(state_history) {
          history[[i]] <- list(period=i,fitted=prior,innovation=err,level=level)
          if(fixed_trend) history[[i]]$trend <- slope
        }
      }
      projected <- level+slope*cumsum(phi^seq_len(h))
      result <- list(forecast=.d_fmt(projected),level=.scm_text(level),sse=.scm_text(sse))
      if(state_history) {
        result$state_history <- history
        result$parameters <- list(initial_level=.scm_num(initial_level),smoothing_level=a)
        if(fixed_trend) result$parameters <- c(result$parameters,list(initial_trend=.scm_num(initial_trend),smoothing_trend=b))
        if(damped_trend) result$parameters$damping_trend <- phi
      }
      if (fixed_trend) result$slope <- .scm_text(slope)
      result
    }
    if (!is.null(confidence) && is.null(fit$status)) {
      param <- fit$parameters
      a <- if(is.null(alpha)) param$smoothing_level else .d_prob(alpha)
      b <- if(is.null(trend)) 0 else if(fixed_trend) .d_prob(beta) else param$smoothing_trend
      g <- if(is.null(seasonal)) 0 else param$smoothing_seasonal
      damp <- if(!damped_trend) 1 else if(fixed_trend) .d_prob(damping_parameter) else param$damping_trend
      lag <- seq_len(h-1L)
      impulse <- a+b*cumsum(damp^lag)
      if(!is.null(seasonal)) impulse <- impulse+g*(lag %% seasonal_periods==0L)
      s2 <- .scm_num(fit$sse)/cutoff
      variance <- s2*(1+c(0,cumsum(impulse^2)))
      q <- if(is.null(alpha)) stats::qnorm((1+confidence)/2) else stats::qt((1+confidence)/2,cutoff)
      width <- q*sqrt(variance)
      point <- vapply(fit$forecast,.scm_num,0)
      .scm_require(all(is.finite(c(variance,point-width,point+width))),"ERR_INTERVAL_PRECISION")
      fit <- c(fit,list(lower=.d_real(point-width),upper=.d_real(point+width),forecast_variance=.d_real(variance),
                        innovation_variance=s2,interval_method=if(is.null(alpha)) "conditional_gaussian" else "fixed_student_t"))
    }
    if (score_holdout && is.null(fit$status)) fit <- .d_holdout(fit,series,cutoff,h)
    fit
  })())
}

demand_fit_regression <- function(design_matrix, target, future_design, weights = NULL, confidence = 0.95,
                                  training_cutoff=NULL, design_contract=NULL, standardize=NULL,
                                  target_transform="identity",backtransform=NULL,categorical_features=NULL,
                                  fit_diagnostics=FALSE) {
  .scm_calculate("demand.fit_regression", as.list(environment()), {
    supplied <- if(is.matrix(design_matrix)) nrow(design_matrix) else length(design_matrix)
    cutoff <- if(is.null(training_cutoff)) supplied else .d_integer(training_cutoff)
    .scm_require(cutoff>0 && cutoff<=supplied && length(target)==supplied &&
                   (is.null(weights)||length(weights)==supplied),"ERR_TRAINING_SPLIT")
    prefix <- seq_len(cutoff)
    x <- .d_mat(if(is.matrix(design_matrix)) design_matrix[prefix,,drop=FALSE] else design_matrix[prefix])
    y <- unname(vapply(target[prefix], .scm_num, 0))
    newx <- .d_mat(future_design)
    prob <- .d_prob(confidence)
    n <- nrow(x)
    w <- if (is.null(weights)) rep(1, n) else unname(vapply(weights[prefix], .scm_nonnegative, 0))
    .scm_require(length(y) == n && length(w) == n && ncol(x) == ncol(newx) && sum(w > 0) > ncol(x))
    .scm_require(prob > 0 && prob < 1)
    features <- paste0("x",seq_len(ncol(x)))
    decision <- source_type <- scenario <- NULL
    if (!is.null(design_contract)) {
      d <- design_contract
      .scm_require(is.list(d) && all(names(d) %in% c("feature_names","as_of","training_known_at",
                    "future_known_at","future_source","scenario_id")),"ERR_DESIGN_CONTRACT")
      features <- unname(vapply(d$feature_names,.p_id,""))
      .scm_require(length(features)==ncol(x) && !anyDuplicated(features),"ERR_DESIGN_CONTRACT")
      decision <- .d_integer(d$as_of)
      .scm_require(length(d$training_known_at)==supplied && length(d$future_known_at)==nrow(newx),
                   "ERR_DESIGN_CONTRACT")
      dates <- c(vapply(d$training_known_at[prefix],.d_integer,0L),vapply(d$future_known_at,.d_integer,0L))
      .scm_require(all(dates<=decision),"ERR_FUTURE_FEATURE")
      source_type <- .p_id(d$future_source)
      .scm_require(source_type %in% c("known","scenario"),"ERR_DESIGN_CONTRACT")
      scenario <- d$scenario_id
      if (source_type=="scenario") .p_id(scenario) else .scm_require(is.null(scenario),"ERR_DESIGN_CONTRACT")
    }
    levels <- list()
    unknown_training <- rep(FALSE,cutoff)
    if (!is.null(categorical_features)) {
      .scm_require(is.list(categorical_features) && length(categorical_features)>0L &&
                   !is.null(names(categorical_features)) && !anyDuplicated(names(categorical_features)),"ERR_DESIGN_CONTRACT")
      for (key in .p_sort(names(categorical_features))) {
        .p_id(key)
        spec <- categorical_features[[key]]
        .scm_require(setequal(names(spec),c("reference","training","future")) && length(spec$training)==supplied &&
                     length(spec$future)==nrow(newx),"ERR_DESIGN_CONTRACT")
        labels <- vapply(spec$training[prefix],.p_id,"",USE.NAMES=FALSE)
        future <- vapply(spec$future,.p_id,"",USE.NAMES=FALSE)
        base <- .p_id(spec$reference)
        seen <- unique(labels[w>0])
        .scm_require(base %in% seen && all(future %in% seen),"ERR_UNKNOWN_CATEGORY")
        extra <- .p_sort(setdiff(seen,base))
        levels[[key]] <- as.list(c(base,extra))
        unknown_training <- unknown_training | !labels %in% seen
        for (label in extra) {
          column <- paste0(key,"=",label)
          .scm_require(!column %in% features,"ERR_DESIGN_CONTRACT")
          features <- c(features,column)
          x <- cbind(x,as.numeric(labels==label))
          newx <- cbind(newx,as.numeric(future==label))
        }
      }
      .scm_require(sum(w>0)>ncol(x))
    }
    scaling <- stats::setNames(list(),character())
    if (!is.null(standardize)) {
      columns <- unname(vapply(standardize,.p_id,""))
      .scm_require(!is.null(design_contract) && !anyDuplicated(columns) && all(columns %in% features),
                   "ERR_DESIGN_CONTRACT")
      for (key in columns) {
        pos <- match(key,features)
        keep <- w>0
        center <- stats::weighted.mean(x[keep,pos],w[keep])
        scale <- sqrt(stats::weighted.mean((x[keep,pos]-center)^2,w[keep]))
        .scm_require(scale>0,"ERR_CONSTANT_FEATURE")
        x[,pos] <- (x[,pos]-center)/scale
        newx[,pos] <- (newx[,pos]-center)/scale
        scaling[[key]] <- list(center=center,scale=scale)
      }
    }
    .scm_require(target_transform %in% c("identity","log"),"ERR_TARGET_TRANSFORM")
    if(target_transform=="log") {
      .scm_require(length(backtransform)==1L && backtransform %in% c("median","lognormal_mean") && all(y>0),
                   "ERR_TARGET_TRANSFORM")
      y <- log(y)
    } else .scm_require(is.null(backtransform),"ERR_TARGET_TRANSFORM")
    .scm_require(.ec_bool(fit_diagnostics))
    weighted_x <- x[w>0,,drop=FALSE]*sqrt(w[w>0])
    singular <- svd(weighted_x,nu=0L,nv=0L)$d
    tol <- max(dim(weighted_x))*.Machine$double.eps
    .scm_require(min(singular)>max(singular)*tol, "ERR_RANK_DEFICIENT")
    fit <- stats::lm.wfit(x, y, w, tol=tol)
    .scm_require(fit$rank == ncol(x), "ERR_RANK_DEFICIENT")
    var <- sum(w * fit$residuals^2)/fit$df.residual
    estimate <- as.vector(newx %*% fit$coefficients)
    # QR pivoting gives the inverse Gram matrix in pivoted column order.
    cov <- chol2inv(qr.R(fit$qr))
    z <- newx[, fit$qr$pivot, drop = FALSE]
    leverage <- pmax(0, rowSums((z %*% cov) * z))
    t <- stats::qt((1+prob)/2, fit$df.residual)
    intervals <- function(scale) lapply(seq_along(scale), function(i) {
      width <- t * sqrt(var*scale[i])
      as.list(c(estimate[i]-width, estimate[i]+width))
    })
    means <- intervals(leverage)
    individual <- intervals(1+leverage)
    if (target_transform=="log") {
      adjustment <- if(backtransform=="lognormal_mean") var/2 else 0
      means <- lapply(means,function(v) as.list(exp(unlist(v)+adjustment)))
      individual <- lapply(individual,function(v) as.list(exp(unlist(v))))
      estimate <- exp(estimate+adjustment)
      positive <- c(estimate,unlist(means),unlist(individual))
      .scm_require(all(is.finite(positive) & positive>0),"ERR_BACKTRANSFORM_RANGE")
    }
    out <- list(coefficients=.d_real(fit$coefficients),rank=fit$rank,df_residual=fit$df.residual,
                forecast=.d_real(estimate),mean_intervals=means,prediction_intervals=individual,
                residuals=.d_real(fit$residuals))
    if (fit_diagnostics) {
      out$fit_diagnostics <- list(condition_number=max(singular)/min(singular),
          singular_values=.d_real(singular), weighted_rss=var*fit$df.residual,
          training_rows=as.list(which(w>0)), leverage=.d_real(rowSums(qr.Q(fit$qr)^2)))
    }
    if (any(unknown_training)) out$residuals[unknown_training] <- rep(list(NULL),sum(unknown_training))
    if (!is.null(training_cutoff) || !is.null(design_contract) || target_transform!="identity" || !is.null(categorical_features)) {
      out$residual_variance <- var
      out$design <- list(feature_names=as.list(features),training_cutoff=cutoff,as_of=decision,
                         future_source=source_type,scenario_id=scenario,standardization=scaling,
                         target_transform=target_transform,backtransform=backtransform)
      if(!is.null(categorical_features)) out$design$categorical_levels <- levels
    }
    out
  })
}

demand_fit_arima <- function(series, training_cutoff, horizon, order = c(0L, 1L, 0L),
                             seasonal_order = c(0L, 0L, 0L, 0L), confidence = 0.95,
                             xreg = NULL, future_xreg = NULL, deterministic = "none", training_artifact = FALSE,
                             fit_diagnostics = FALSE) {
  .scm_calculate("demand.fit_arima", as.list(environment()), {
    cutoff <- .d_integer(training_cutoff)
    h <- .d_integer(horizon)
    .scm_require(cutoff >= 2L && cutoff <= length(series) && h > 0)
    y <- .d_series(series[seq_len(cutoff)], nonnegative = FALSE)
    o <- unname(vapply(order, .d_integer, 0L))
    so <- unname(vapply(seasonal_order, .d_integer, 0L))
    p <- .d_prob(confidence)
    .scm_require(length(o) == 3L && length(so) == 4L && p > 0 && p < 1)
    .scm_require(!any(so[1:3]!=0L) || so[4L]>=2L)
    .scm_require(deterministic %in% c("none","constant","linear") && is.null(xreg)==is.null(future_xreg))
    .scm_require(is.logical(training_artifact) && length(training_artifact)==1L && !is.na(training_artifact))
    .scm_require(.ec_bool(fit_diagnostics))
    extra <- list()
    reg <- NULL
    pred <- NULL
    if (identical(o, c(0L,1L,0L)) && !any(so[1:3] != 0L) && is.null(xreg) && deterministic=="none") {
      sig2 <- mean(diff(y)^2)
      pred <- rep(utils::tail(y, 1L), h)
      se <- sqrt(sig2 * seq_len(h))
      if (fit_diagnostics) {
        ll <- if(sig2>0) -(cutoff-1)*(log(2*pi)+log(sig2)+1)/2 else NULL
        extra$fit_diagnostics <- list(training_rows=as.list(seq.int(2L,cutoff)),
             standardized_innovations=if(sig2>0) as.list(diff(y)/sqrt(sig2)) else rep(list(NULL),cutoff-1),
             log_likelihood=ll, aic=if(!is.null(ll)) 2-2*ll else NULL, estimated_parameters=1L)
      }
      if (training_artifact) sample <- .d_arima_sample(y,NULL,deterministic,1L,0L,so[4L])
    } else {
      .scm_require(cutoff>sum(o)+sum(so[1:3])+1)
      future <- NULL
      if (!is.null(xreg)) {
        reg <- if(is.matrix(xreg)) xreg[seq_len(min(cutoff,nrow(xreg))),,drop=FALSE] else xreg[seq_len(min(cutoff,length(xreg)))]
        reg <- .d_mat(reg)
        future <- .d_mat(future_xreg)
        .scm_require(nrow(reg)==cutoff && nrow(future)==h && ncol(reg)==ncol(future) && ncol(reg)>0L,
                     "ERR_EXOGENOUS_DESIGN")
      }
      if (deterministic!="none") {
        time <- if(deterministic=="constant") rep(1,cutoff+h) else seq_len(cutoff+h)
        reg <- cbind(time[seq_len(cutoff)],reg)
        future <- cbind(time[cutoff+seq_len(h)],future)
      }
      if (!is.null(reg) || training_artifact) sample <- .d_arima_sample(y,reg,deterministic,o[2L],so[2L],so[4L])
      if (!is.null(reg)) {
        differenced <- .d_mat(sample$differenced_design)
        .scm_require(nrow(differenced)>=ncol(reg) && qr(differenced)$rank==ncol(reg),"ERR_RANK_DEFICIENT")
        constant <- apply(reg,2L,function(x) all(x==x[1L]))
        labels <- rep("const",ncol(reg))
        if (any(!constant)) labels[!constant] <- paste0("x",seq_len(sum(!constant)))
        colnames(reg) <- colnames(future) <- labels
      }
      fit <- tryCatch(stats::arima(y,xreg=reg,order=o,seasonal=list(order=so[1:3],period=max(1L,so[4L])),
                         include.mean=FALSE,method="ML"),error=function(e) NULL)
      if (!is.null(fit) && fit$code==0L) {
        preddata <- stats::predict(fit,n.ahead=h,newxreg=future)
        sig2 <- fit$sigma2
        pred <- preddata$pred
        se <- preddata$se
        coefficients <- stats::coef(fit)
        labels <- as.character(names(coefficients))
        labels <- sub("^ar","ar.L",labels)
        labels <- sub("^ma","ma.L",labels)
        for (prefix in c("sar","sma")) {
          match <- startsWith(labels,prefix)
          lag <- as.integer(sub(prefix,"",labels[match],fixed=TRUE))*so[4L]
          if(any(match)) labels[match] <- paste0(sub("s","",prefix),".S.L",lag)
        }
        names(coefficients) <- labels
        extra <- list(parameters=as.list(c(coefficients,sigma2=as.numeric(sig2))))
        if (fit_diagnostics) {
          kept <- seq.int(1L+o[2L]+so[2L]*so[4L],cutoff)
          innovations <- as.numeric(stats::residuals(fit))[kept]/sqrt(sig2)
          extra$fit_diagnostics <- list(training_rows=as.list(kept),
              standardized_innovations=lapply(innovations,function(v) if(is.finite(v)) v else NULL),
              log_likelihood=as.numeric(stats::logLik(fit)), aic=fit$aic,
              estimated_parameters=length(coefficients)+1L)
        }
      }
    }
    if (is.null(pred)) {
      list(status="NOT_CONVERGED",code="ERR_ARIMA_CONVERGENCE")
    } else {
      if (training_artifact) extra$training <- sample
      q <- stats::qnorm((1+p)/2)
      c(list(forecast=.d_real(pred),lower=.d_real(pred-q*se),upper=.d_real(pred+q*se),
             innovation_variance=as.numeric(sig2)),extra)
    }
  },limits="Regression with native Gaussian ARIMA errors; deterministic columns precede supplied regressors.")
}

demand_reconcile <- function(base_forecasts, summing_matrix, method = "ols", covariance = NULL,
                             bottom_indices = NULL, nonnegative = FALSE, error_samples = NULL, shrinkage = NULL, node_ids=NULL, training=NULL) {
  .scm_calculate("demand.reconcile", as.list(environment()), {
    y <- unname(vapply(base_forecasts, .scm_num, 0))
    s <- .d_mat(summing_matrix)
    .scm_require(nrow(s) == length(y) && ncol(s) > 0L && all(s >= 0) && method %in% c("ols","wls","mint","bottom_up","mint_shrink"))
    .scm_require(is.logical(nonnegative) && length(nonnegative) == 1L && !is.na(nonnegative))
    .scm_require(qr(s)$rank == ncol(s), "ERR_RANK_DEFICIENT")
    meta <- list()
    if(!is.null(node_ids)) {
      ids <- unname(vapply(node_ids,.p_id,""))
      .scm_require(length(ids)==length(y) && !anyDuplicated(ids),"ERR_HIERARCHY_NODES")
    }
    if(!is.null(training)) {
      .scm_require(!is.null(node_ids) && method=="mint_shrink" && is.null(error_samples),"ERR_ERROR_TRAINING")
      cutoff <- .p_day(training$known_at)
      horizon <- .p_day(training$horizon)
      .scm_require(horizon>0,"ERR_ERROR_TRAINING")
      vintages <- list()
      for(r in .p_named(training$records)) {
        origin <- .p_day(r$origin)
        target <- .p_day(r$target)
        known <- .p_day(r$known_at)
        .scm_require(origin<target && target<=known,"ERR_ERROR_TRAINING")
        if(known>cutoff || target-origin!=horizon) next
        k <- as.character(origin)
        pub <- as.character(known)
        .scm_require(is.null(vintages[[k]][[pub]]),"ERR_AMBIGUOUS_ERROR_VINTAGE")
        vintages[[k]][[pub]] <- r
      }
      vintages <- vintages[order(as.numeric(names(vintages)))]
      selected <- lapply(vintages,function(v) v[[which.max(as.numeric(names(v)))]])
      error_samples <- lapply(selected,function(r) {
        .scm_require(setequal(names(r$errors),ids),"ERR_HIERARCHY_NODES")
        unname(r$errors[ids])
      })
      meta$training_ids <- unname(lapply(selected,"[[","id"))
    }
    if (method=="mint_shrink") {
      .scm_require(is.null(covariance))
      errors <- .d_mat(error_samples)
      n <- nrow(errors)
      .scm_require(n>=3L && ncol(errors)==length(y))
      centered <- sweep(errors,2L,colMeans(errors),"-")
      sample <- crossprod(centered)/(n-1L)
      variances <- diag(sample)
      .scm_require(all(variances>0),"ERR_ZERO_VARIANCE")
      if (is.null(shrinkage)) {
        z <- sweep(centered,2L,sqrt(variances),"/")
        cross <- crossprod(z)
        offdiag <- row(cross)!=col(cross)
        denom <- sum((cross[offdiag]/(n-1L))^2)
        variance_products <- crossprod(z^2)-cross^2/n
        numerator <- n/(n-1L)^3*sum(variance_products[offdiag])
        weight <- if (denom>0) min(1,max(0,numerator/denom)) else 1
      } else weight <- .d_prob(shrinkage)
      covariance <- (1-weight)*sample+weight*diag(variances,length(y))
      meta <- c(meta,list(shrinkage=weight,covariance=lapply(seq_along(y),function(i) .d_real(covariance[i,]))))
    } else .scm_require(is.null(error_samples) && is.null(shrinkage))
    if (method %in% c("ols","bottom_up")) .scm_require(is.null(covariance))
    if (method == "bottom_up") {
      idx <- unname(vapply(bottom_indices, .d_integer, 0L)) + 1L
      .scm_require(length(idx) == ncol(s) && all(idx <= length(y)) && !anyDuplicated(idx))
      .scm_require(all(s[idx,,drop = FALSE] == diag(ncol(s))))
      b <- y[idx]
      .scm_require(!nonnegative || all(b >= 0), "ERR_NEGATIVE_BOTTOM_FORECAST")
    } else {
      z <- y
      x <- s
      if (method != "ols") {
        w <- .d_mat(covariance)
        .scm_require(identical(dim(w), c(length(y),length(y))) && isSymmetric(w))
        if (method == "wls") .scm_require(all(w == diag(diag(w), length(y))))
        l <- tryCatch(t(chol(w)), error = function(e) .scm_fail("ERR_COVARIANCE_NOT_POSITIVE_DEFINITE"))
        z <- forwardsolve(l, y)
        x <- forwardsolve(l, s)
      }
      b <- as.vector(qr.solve(x, z))
      if (nonnegative && any(b < 0)) {
        grad <- function(v) as.vector(2*crossprod(x, x %*% v-z))
        fit <- stats::optim(pmax(0,b), function(v) sum((x %*% v-z)^2), gr = grad,
                            method = "L-BFGS-B", lower = rep(0, length(b)),
                            control = list(pgtol = 1e-10, factr = 100))
        .scm_require(fit$convergence == 0L, "ERR_RECONCILIATION")
        b <- fit$par
      }
    }
    fitted <- as.vector(s %*% b)
    if(!is.null(node_ids)) {
      meta$adjustment_by_node <- stats::setNames(.d_real(fitted-y),ids)
      meta$forecast_by_node <- stats::setNames(.d_real(fitted),ids)
      meta["error_covariance_used"] <- list(if(method!="bottom_up") {
        weight_matrix <- if(method=="ols") diag(length(y)) else w
        lapply(seq_along(y),function(i) .d_real(weight_matrix[i,]))
      })
    }
    c(list(forecast = .d_real(fitted), bottom = .d_real(b), rank = ncol(s)),meta)
  })
}

demand_backtest <- function(series, origins, horizons, method = "last", window = 1L, seasonal_period = 1L,
                            observation_vintages = NULL, predictive_quantiles = NULL, interval = NULL, forecast_confidence = NULL,
                            inventory_policy = NULL, inventory_replay = NULL, percentage_metrics = FALSE, pipeline = NULL, evaluation = NULL, training_window = NULL) {
  .scm_calculate("demand.backtest", as.list(environment()), (function() {
    if(!is.null(pipeline)) .scm_require(identical(method,"last") && window==1 && seasonal_period==1 &&
                                         is.null(inventory_policy) && is.null(inventory_replay),"ERR_FORECAST_PIPELINE")
    origin_fits <- list()
    if (identical(method,"naive")) method <- "last"
    .scm_require(is.logical(percentage_metrics) && length(percentage_metrics)==1L && !is.na(percentage_metrics))
    y <- .d_series(series, missing=!is.null(evaluation), nonnegative=FALSE)
    omitted <- unavailable <- bucket <- list()
    if(!is.null(evaluation)) {
      .scm_require(is.list(evaluation) && all(names(evaluation) %in% c("target_segments","outcome_status","training_basis")),"ERR_EVALUATION")
      demand_basis <- .mb_value(evaluation$training_basis,"demand")
      .scm_require(demand_basis %in% c("demand","sales"),"ERR_EVALUATION")
      segments <- vapply(.mb_value(evaluation$target_segments,rep("all",length(y))),.p_id,"")
      states <- vapply(.mb_value(evaluation$outcome_status,ifelse(is.na(y),"missing","observed")),.p_id,"")
      .scm_require(length(segments)==length(y) && length(states)==length(y) &&
                   all(states %in% c("observed","censored","missing")) && all(states!="observed" | !is.na(y)),"ERR_EVALUATION")
      .scm_require(all(states=="observed") || (is.null(inventory_replay) && is.null(inventory_policy)),"ERR_INVENTORY_OUTCOME_UNKNOWN")
    }
    h <- sort(vapply(horizons, .d_integer, 0L))
    o <- sort(vapply(origins, .d_integer, 0L))
    .scm_require(!anyDuplicated(o) && !anyDuplicated(h))
    .scm_require(length(h) && all(h > 0) && length(o))
    errors <- scaled <- stats::setNames(vector("list", length(h)), as.character(h))
    predictions <- list()
    vintages <- vector("list",length(y))
    if (!is.null(observation_vintages)) for (r in observation_vintages) {
      period <- .d_integer(r$period)+1L
      known <- .d_integer(r$known_at)
      .scm_require(period<=length(y) && known>=period-1L,"ERR_OBSERVATION_VINTAGE")
      key <- as.character(known)
      .scm_require(is.null(vintages[[period]][[key]]),"ERR_OBSERVATION_VINTAGE")
      checked <- .scm_num(r$value)
      vintages[[period]][[key]] <- if (is.null(inventory_replay)) checked else r$value
    }
    quantiles <- losses <- coverage <- list()
    levels <- NULL
    scores <- list()
    inventory_costs <- list()
    if (!is.null(inventory_policy)) {
      .scm_require(setequal(names(inventory_policy),c("opening_stock","underage_cost","overage_cost","lot_multiple","minimum_order")) &&
                   method %in% c("last","seasonal_naive") && all(y>=0),"ERR_INVENTORY_POLICY")
      opening <- .scm_nonnegative(inventory_policy$opening_stock)
      under <- .scm_nonnegative(inventory_policy$underage_cost)
      over <- .scm_nonnegative(inventory_policy$overage_cost)
      increment <- .scm_nonnegative(inventory_policy$lot_multiple)
      .scm_require(min(under,over,increment)>0,"ERR_INVENTORY_POLICY")
      minimum <- .scm_nonnegative(inventory_policy$minimum_order)
      fractile <- under/(under+over)
    }
    if (!is.null(forecast_confidence)) {
      forecast_confidence <- .d_prob(forecast_confidence)
      .scm_require(is.null(interval) && is.null(predictive_quantiles) && forecast_confidence>0 && forecast_confidence<1,"ERR_INTERVAL_PROFILE")
    }
    limits <- if(is.null(interval)) NULL else vapply(interval,.d_prob,0)
    if (!is.null(limits)) .scm_require(!is.null(predictive_quantiles) && length(limits)==2L && limits[1L]<limits[2L],"ERR_QUANTILE_GRID")
    if (!is.null(predictive_quantiles)) for (r in predictive_quantiles) {
      origin <- .d_integer(r$origin)
      lead <- .d_integer(r$horizon)
      .scm_require(origin %in% o && lead %in% h,"ERR_FORECAST_VINTAGE")
      .scm_require(.d_integer(r$known_at)<=origin,"ERR_FORECAST_VINTAGE")
      key <- paste(origin,lead,sep="/")
      .scm_require(is.null(quantiles[[key]]) && length(r$quantiles)>0L,"ERR_QUANTILE_GRID")
      probs <- vapply(names(r$quantiles),.d_prob,0)
      values <- vapply(r$quantiles,.scm_num,0)
      .scm_require(length(probs)==length(values) && all(probs>0 & probs<1) && !anyDuplicated(probs),"ERR_QUANTILE_GRID")
      ix <- order(probs)
      .scm_require(!is.unsorted(values[ix]),"ERR_QUANTILE_GRID")
      grid <- unname(probs[ix])
      .scm_require(is.null(levels) || identical(levels,grid),"ERR_QUANTILE_GRID")
      levels <- grid
      if (!is.null(limits)) .scm_require(all(limits %in% probs),"ERR_QUANTILE_GRID")
      quantiles[[key]] <- list(probs=unname(probs[ix]),values=unname(values[ix]))
    }
    if (!is.null(predictive_quantiles)) .scm_require(length(levels)>0L,"ERR_QUANTILE_GRID")
    replay_targets <- replay_basis <- list()
    if (!is.null(inventory_replay)) {
      protection <- .p_day(inventory_replay$protection_periods)
      .scm_require(protection>0L,"ERR_INVENTORY_REPLAY")
    }
    for (origin in o) {
      n <- origin + 1L
      .scm_require(n <= length(y))
      size <- if (is.null(training_window)) n else .d_integer(training_window)
      .scm_require(size >= 1L && size <= n, "ERR_TRAINING_WINDOW")
      indices <- seq.int(n-size+1L, n)
      train <- y[indices]
      if (!is.null(inventory_replay)) observed <- series[indices]
      if (!is.null(observation_vintages)) {
        observed <- lapply(vintages[indices],function(records) {
        days <- as.integer(names(records))
        known <- which(days<=origin)
        if(!length(known) && !is.null(evaluation)) return(NA_real_)
        .scm_require(length(known)>0L,"ERR_MISSING_VINTAGE")
        records[[known[which.max(days[known])]]]
        })
        train <- .d_series(observed,missing=!is.null(evaluation),nonnegative=FALSE)
      }
      incomplete <- !is.null(evaluation) && is.null(observation_vintages) && demand_basis=="demand" &&
                    any(states[indices]!="observed")
      if(!is.null(evaluation) && (anyNA(train) || incomplete)) {
        unavailable[[length(unavailable)+1L]] <- origin
        next
      }
      if (!is.null(pipeline)) {
        fitted <- .d_rolling_model(train,max(h),pipeline,forecast_confidence)
        if(fitted$status!="OK") return(list(status=fitted$status,code=fitted$value$code))
        pred <- fitted$value$forecast
        ci <- fitted$value
        origin_fits[[as.character(origin)]] <- fitted$value$origin_fit
      } else pred <- .d_baseline(train, max(h), method, .d_integer(window), .d_integer(seasonal_period), "error")
      if (!is.null(inventory_replay)) {
        fit <- .ir_target(observed,method,window,seasonal_period,protection,
                          if(!is.null(observation_vintages)) vintages, offset=n-size)
        replay_targets[[as.character(origin)]] <- fit$total
        replay_basis[[as.character(origin)]] <- fit$trace
      }
      if (is.null(pipeline) && !is.null(forecast_confidence))
        ci <- .d_intervals(train,pred,method,.d_integer(seasonal_period),forecast_confidence,NULL)
      if (!is.null(inventory_policy)) {
        period <- if(method=="last") 1L else .d_integer(seasonal_period)
        df <- size-period
        .scm_require(df>0L,"ERR_INSUFFICIENT_INNOVATIONS")
        .scm_require(all(train>=0),"ERR_INVENTORY_POLICY")
        s2 <- mean(diff(train,lag=period)^2)
        q <- if (under==over) 0 else stats::qt(fractile,df)
      }
      scale <- if (size > 1L) mean(abs(diff(train))) else 0
      for (k in h[h + n <= length(y)]) {
        key <- as.character(k)
        if(!is.null(evaluation) && states[n+k]!="observed") {
          omitted[[length(omitted)+1L]] <- list(origin=origin,horizon=k,segment=segments[[n+k]],
                status=states[[n+k]],forecast=.scm_text(pred[k]))
          next
        }
        actual <- y[n+k]
        err <- pred[k] - actual
        predictions[[length(predictions)+1L]] <- list(origin = origin, horizon = k, actual = .scm_text(actual),
                                                       forecast = .scm_text(pred[k]), error = .scm_text(err))
        if (!is.null(inventory_policy)) {
          # Each shock changes every future forecast for its own seasonal phase.
          sensitivity <- 1+(seq_len(k)-1L)%/%period
          target <- sum(pred[seq_len(k)])+q*sqrt(s2*sum(sensitivity^2))
          net <- max(0,target-opening)
          if (q==0 || s2==0) {
            total <- Reduce(.q_plus,lapply(pred[seq_len(k)],.q),init=.q(0))
            gap <- .q_plus(total,.q(opening),-1)
            order_qty <- 0
            if (gap[1L]>0) {
              if (.q_cmp(gap,.q(minimum))<0) gap <- .q(minimum)
              multiple <- .q_div(gap,.q(increment))
              order_qty <- ceiling(.q_value(multiple))*increment
            }
          } else order_qty <- if(net>0) ceiling(max(net,minimum)/increment)*increment else 0
          available <- opening+order_qty
          demand <- sum(y[n+seq_len(k)])
          shortage <- max(0,demand-available)
          excess <- max(0,available-demand)
          cost <- shortage*under+excess*over
          decision <- list(order_qty=order_qty,available=available,actual_demand=demand,
                           shortage=shortage,excess=excess,realized_cost=cost)
          predictions[[length(predictions)]]$inventory_decision <- lapply(decision,.scm_text)
          inventory_costs[[key]] <- c(inventory_costs[[key]],cost)
        }
        if (!is.null(forecast_confidence)) {
          lo <- ci$lower[[k]]
          hi <- ci$upper[[k]]
          predictions[[length(predictions)]]$lower <- lo
          predictions[[length(predictions)]]$upper <- hi
          coverage[[key]] <- c(coverage[[key]],actual>=lo && actual<=hi)
          score <- hi-lo+2/(1-forecast_confidence)*max(lo-actual,actual-hi,0)
          scores[[key]] <- c(scores[[key]],score)
        }
        if (!is.null(predictive_quantiles)) {
          qs <- quantiles[[paste(origin,k,sep="/")]]
          .scm_require(!is.null(qs),"ERR_MISSING_QUANTILES")
          for (j in seq_along(qs$probs)) {
            p <- qs$probs[j]
            residual <- actual-qs$values[j]
            label <- .scm_text(p)
            losses[[key]][[label]] <- c(losses[[key]][[label]],max(p*residual,(p-1)*residual))
          }
          if (!is.null(limits)) {
            bounds <- qs$values[match(limits,qs$probs)]
            coverage[[key]] <- c(coverage[[key]],actual>=bounds[1L] && actual<=bounds[2L])
          }
        }
        if(!is.null(evaluation)) {
          label <- segments[[n+k]]
          bucket[[label]][[key]] <- rbind(bucket[[label]][[key]],c(err,if(scale>0) abs(err)/scale else NA_real_))
        }
        errors[[key]] <- c(errors[[key]], err)
        scaled[[key]] <- c(scaled[[key]], if (scale > 0) abs(err)/scale else NA_real_)
      }
    }
    metrics <- lapply(names(errors), function(key) {
      e <- errors[[key]]
      row <- list(bias = if (length(e)) .scm_text(mean(e)), mae = if (length(e)) .scm_text(mean(abs(e))),
           rmse = if (length(e)) .scm_text(sqrt(mean(e^2))),
           mase = if (length(scaled[[key]]) && !anyNA(scaled[[key]])) .scm_text(mean(scaled[[key]])))
      if (!is.null(predictive_quantiles)) {
        labels <- vapply(levels,.scm_text,"")
        row$pinball <- stats::setNames(lapply(labels,function(p) {
          values <- losses[[key]][[p]]
          if(length(values)) .scm_text(mean(values))
        }),labels)
        if (!is.null(limits)) row["interval_coverage"] <- list(if(length(coverage[[key]])) .scm_text(mean(coverage[[key]])))
      }
      if (!is.null(inventory_policy)) row["mean_inventory_cost"] <- list(
        if(length(inventory_costs[[key]])) .scm_text(mean(inventory_costs[[key]])))
      if (!is.null(forecast_confidence)) {
        row["interval_coverage"] <- list(if(length(coverage[[key]])) .scm_text(mean(coverage[[key]])))
        row["mean_interval_score"] <- list(if(length(scores[[key]])) mean(scores[[key]]))
      }
      row
    })
    out <- list(predictions=predictions,metrics=stats::setNames(metrics,names(errors)))
    if(!is.null(evaluation)) {
      report <- list()
      for(label in .p_sort(unique(segments))) for(k in as.character(h)) {
        m <- bucket[[label]][[k]]
        count <- if(is.null(m)) 0L else nrow(m)
        report[[label]][[k]] <- list(count=count,bias=if(count) .scm_text(mean(m[,1])),
            mae=if(count) .scm_text(mean(abs(m[,1]))),rmse=if(count) .scm_text(sqrt(mean(m[,1]^2))),
            mase=if(count && !anyNA(m[,2])) .scm_text(mean(m[,2])))
      }
      out$segment_metrics <- report
      out$excluded_outcomes <- omitted
      out$unavailable_origins <- unavailable
    }
    if(!is.null(pipeline)) out$origin_fits <- origin_fits
    if (percentage_metrics) {
      target <- vapply(predictions,function(row) row$origin+row$horizon,0)
      percent <- list()
      for (j in seq_along(predictions)) {
        row <- predictions[[j]]
        key <- as.character(row$horizon)
        actual <- y[target[j]+1L]
        if (actual!=0) percent[[key]] <- c(percent[[key]],100*abs(.scm_num(row$error)/actual))
        out$predictions[[j]]$target_period <- target[j]
      }
      for (k in names(out$metrics)) {
        ratios <- percent[[k]]
        out$metrics[[k]]["mape"] <- list(if(length(ratios)) .scm_text(mean(ratios)))
        out$metrics[[k]]$mape_count <- length(ratios)
        out$metrics[[k]]$zero_actuals <- length(errors[[k]])-length(ratios)
      }
      out$overlap <- list(forecast_pairs=length(target),unique_target_periods=length(unique(target)),
                          repeated_target_periods=sum(table(target)>1))
    }
    if (!is.null(inventory_replay)) {
      out$inventory_replay <- .ir_run(inventory_replay,series,o,replay_targets)
      cutoff <- if(is.null(inventory_replay$end_period)) length(series)-1L else inventory_replay$end_period
      out$inventory_replay$decision_inputs <- replay_basis[as.integer(names(replay_basis))<cutoff]
    }
    out
  })())
}

demand_offer_scenarios <- function(opportunities, scenarios, firm_orders, forecast_population=NULL) {
  inp <- as.list(environment())
  .p_seed("demand.offer_scenarios", inp, function() {
    if(!is.null(forecast_population) || any(vapply(firm_orders,function(r) !is.null(r$opportunity_id),FALSE)))
      return(.d_offer_coverage(opportunities,scenarios,firm_orders,forecast_population))
    opp <- .p_named(opportunities)
    firm <- .p_named(firm_orders)
    worlds <- .p_named(scenarios)
    .p_check(!length(intersect(names(opp), names(firm))))
    need <- stats::setNames(list(), character())
    for (row in firm) {
      id <- .p_id(row$material)
      need[[id]] <- .p_limit(.c_get(need, id) + .p_dec(row$qty))
    }
    opts <- lapply(opp, function(row) list(group = .p_id(row$group), material = .p_id(row$material),
                                            qty = .p_dec(row$qty)))
    total <- 0
    outcomes <- lapply(.p_sort(names(worlds)), function(id) {
      state <- worlds[[id]]
      selected <- vapply(state$selected, .p_id, "")
      .p_check(all(selected %in% names(opts)) && !anyDuplicated(vapply(opts[selected], "[[", "", "group")))
      wt <- .p_dec(state$weight)
      total <<- .p_limit(total + wt)
      demand <- need
      for (item in opts[selected]) demand[[item$material]] <- .p_limit(.c_get(demand, item$material) + item$qty)
      list(id = id, weight = .p_txt(wt), demand = lapply(demand, .p_txt))
    })
    .p_check(total == 1e6)
    list(scenarios = outcomes, firm_demand = lapply(need, .p_txt))
  })
}

demand_reservation_value <- function(scenarios, baseline_capacity, option_capacity,
                                     reservation_fee, exercise_cost, existing_reservations=NULL, terms=NULL) {
  inp <- as.list(environment())
  .p_seed("demand.reservation_value", inp, function() {
    if(!is.null(terms)) {
      option <- .q_nonnegative(option_capacity)
      if(!is.null(existing_reservations)) for(r in .p_named(existing_reservations))
        option <- .q_plus(option,.q_nonnegative(r$qty),-1)
      .p_check(option[1]>=0,"ERR_CAPACITY_OVERBOOKED")
      return(.d_dated_option(scenarios,.q_nonnegative(baseline_capacity),option,.q_nonnegative(reservation_fee),
                             .q_nonnegative(exercise_cost),terms))
    }
    rows <- .p_named(scenarios)
    cap <- .p_dec(baseline_capacity)
    option <- .p_dec(option_capacity)
    if (!is.null(existing_reservations)) {
      booked <- sum(vapply(.p_named(existing_reservations),function(row) .p_dec(row$qty),0))
      .p_check(booked<=option,"ERR_CAPACITY_OVERBOOKED")
      option <- option-booked
    }
    fee <- .p_dec(reservation_fee)
    strike <- .p_dec(exercise_cost)
    weight <- expected <- 0
    out <- lapply(.p_sort(names(rows)), function(id) {
      row <- rows[[id]]
      .p_check(!any(c("reservation_fee","option_capacity","baseline_capacity","existing_reservations") %in% names(row)),
               "ERR_ANTICIPATIVE_RESERVATION")
      p <- .p_dec(row$weight)
      weight <<- .p_limit(weight+p)
      benefit <- .p_limit(.p_dec(row$unit_margin, FALSE) - .p_dec(row$displacement_per_unit) - strike)
      gap <- max(0, .p_dec(row$demand)-cap)
      take <- if (benefit > 0) min(option, gap) else 0
      gain <- .p_ratio(take, benefit, 1e6)
      expected <<- .p_limit(expected + .p_ratio(p, gain, 1e6))
      list(id = id, exercised = .p_txt(take), gross_benefit = .p_txt(gain), net_benefit = .p_txt(gain-fee))
    })
    .p_check(weight == 1e6)
    value <- list(scenarios = out, break_even_fee = .p_txt(expected), expected_net_benefit = .p_txt(expected-fee))
    if (!is.null(existing_reservations)) value$remaining_option_capacity <- .p_txt(option)
    value
  })
}
