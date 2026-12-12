# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.w14_observation <- function(row, key) {
  .p_check(key %in% names(row), "ERR_OBSERVATION_VINTAGE")
  value <- row[[key]]
  if (length(value)==1L && is.atomic(value) && is.na(value)) value <- NULL
  if (!is.null(value)) .q_nonnegative(value)
  stockout <- row[["stockout"]]
  .p_check(!"stockout" %in% names(row) || (is.logical(stockout) && length(stockout)==1L && !is.na(stockout)), "ERR_OBSERVATION_VINTAGE")
  project <- row[["project_id"]]
  if (!is.null(project)) .p_id(project)
  kind <- if (isTRUE(stockout)) "censored" else if (!is.null(project)) "project" else if (is.null(value)) "missing" else "observed"
  list(value=if (kind=="observed") value, kind=kind)
}

.w14_events <- function(x, training, actual) {
  n <- length(training) + length(actual)
  events <- vector("list",n)
  if (!"observation_vintages" %in% names(x)) {
    observations <- c(as.list(training),as.list(actual))
    for (i in seq_along(observations)) {
      datum <- observations[[i]]
      row <- if (is.list(datum) && !is.null(names(datum))) datum else list(qty=datum)
      events[[i]] <- list(c(list(period=i-1L),.w14_observation(row,"qty")))
    }
    return(events)
  }
  .p_check(is.list(x$observation_vintages),"ERR_OBSERVATION_VINTAGE")
  seen <- new.env(parent=emptyenv())
  for (r in x$observation_vintages) {
    t <- .p_day(r$known_at)
    p <- .p_day(r$period)
    k <- paste(p,t,sep="/")
    .p_check(p < n && t >= p && !exists(k,seen,inherits=FALSE), "ERR_OBSERVATION_VINTAGE")
    seen[[k]] <- TRUE
    obs <- .w14_observation(r,"value")
    if (t < n) events[[t+1L]] <- c(events[[t+1L]],list(c(list(period=p),obs)))
  }
  events
}

.w14_estimate <- function(history,method,window,season,horizon) {
  fit <- demand_forecast_baseline(history,horizon,method,window,season,"skip_missing",
                                  observation_periods=seq_along(history)-1L)
  if (fit$status=="ERROR" && identical(fit$value$code,"ERR_INVALID_INPUT")) return(NULL)
  sources <- .wf_value(fit)$used_periods
  values <- lapply(sources,function(s) {
    periods <- unlist(s,use.names=FALSE)
    .q_div(Reduce(.q_plus,lapply(history[periods+1L],.q_nonnegative)),.q(length(periods)))
  })
  list(path=values, sources=sources)
}

.w14_score <- function(errors) {
  avg <- function(terms) .q_text(.q_div(Reduce(.q_plus,terms),.q(length(terms))))
  list(count=length(errors),bias=avg(errors),mae=avg(lapply(errors,abs)),
       mse=avg(lapply(errors,function(v) .q_mul(v,v))))
}

.w14_holdout <- function(x) {
  training <- x$training_series
  actual <- x$realized_demand
  .p_check(length(training)>0L && length(actual)>0L,"ERR_HOLDOUT_HORIZON")
  first <- length(training)
  stop_period <- first+length(actual)-1L
  freeze <- .p_day(x$policy_frozen_at)
  .p_check(freeze < first,"ERR_HOLDOUT_POLICY_LEAKAGE")
  method <- .p_id(x$method)
  .p_check(method %in% c("last","moving_average","seasonal_naive"),"ERR_FORECAST_METHOD")
  window <- .p_day(x$window)
  season <- .p_day(x$seasonal_period)
  policy <- x$inventory_policy
  protection <- .p_day(policy$protection_periods)
  .p_check(min(window,season,protection)>0, "ERR_HOLDOUT_PARAMETER")
  .p_check(!"end_period" %in% names(policy) || .p_day(policy$end_period)==stop_period, "ERR_HOLDOUT_HORIZON")
  for (i in seq_along(actual)) {
    item <- actual[[i]]
    if(is.null(item) || (length(item)==1L && is.atomic(item) && is.na(item))) return(list(status="UNDETERMINED",code="MISSING_REALIZED_DEMAND",period=first+i-1L))
    .q_nonnegative(actual[[i]])
  }
  events <- .w14_events(x,training,actual)
  history <- vector("list",stop_period+1L)
  quality <- rep("missing",stop_period+1L)
  known <- integer(stop_period+1L)
  methods <- c(selected=method,seasonal_naive="seasonal_naive",moving_average="moving_average")
  errors <- stats::setNames(vector("list",length(methods)),names(methods))
  traces <- targets <- list()
  for (i in seq_len(stop_period)) {
    t <- i-1L
    for (r in events[[i]]) {
      j <- r$period+1L
      history[j] <- list(r$value)
      quality[j] <- r$kind
      known[j] <- t
    }
    if (i<first) next
    fits <- list()
    for (name in unique(unname(methods))) {
      fit <- .w14_estimate(history[seq_len(i)],name,window,season,if (name==method) protection else 1L)
      if (is.null(fit)) return(list(status="UNDETERMINED",code="INSUFFICIENT_FORECAST_HISTORY",origin=t,method=name))
      fits[[name]] <- fit
    }
    obs <- .q_nonnegative(actual[[i-first+1L]])
    for (k in names(methods)) errors[[k]] <- c(errors[[k]],list(.q_plus(fits[[methods[[k]]]]$path[[1L]],obs,-1)))
    fit <- fits[[method]]
    target <- Reduce(.q_plus,fit$path)
    targets[[as.character(t)]] <- target
    used <- sort(unique(unlist(fit$sources,use.names=FALSE)))
    rows <- lapply(used,function(p) list(period=p,known_at=known[p+1L],value=.q_text(.q_nonnegative(history[[p+1L]]))))
    kinds <- c("observed","missing","censored","project")
    counts <- stats::setNames(lapply(kinds,function(k) sum(quality[seq_len(i)]==k)),kinds)
    traces[[length(traces)+1L]] <- list(origin=t,target_period=i,actual=.q_text(obs),
        forecast=.q_text(fit$path[[1L]]), moving_average=.q_text(fits$moving_average$path[[1L]]),
        seasonal_naive=.q_text(fits$seasonal_naive$path[[1L]]), protection_forecast=.q_text(target),
        used_periods=as.list(used),inputs=rows,history_counts=counts)
  }
  inv <- .ir_run(policy,actual,seq.int(first-1L,stop_period-1L),targets,realized_start=first)
  for (rule in c("forecast","control")) {
    closing <- lapply(inv[[rule]]$periods[-1L],function(row) .q(row$closing_stock))
    amount <- Reduce(.q_plus,closing)
    inv[[rule]]$stock_periods <- .q_text(amount)
    inv[[rule]]$average_stock <- .q_text(.q_div(amount,.q(length(actual))))
  }
  list(first_holdout_period=first,last_holdout_period=stop_period,policy_frozen_at=freeze,
       forecast_method=method,forecasts=traces,forecast_scores=lapply(errors,.w14_score),inventory=inv)
}
