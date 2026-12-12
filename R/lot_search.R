# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_lot_budget <- function(search) {
  .p_check(is.list(search) && length(search)>0L && !is.null(names(search)) &&
             !anyDuplicated(names(search)) && all(names(search) %in% c("node_limit","time_limit_seconds")),
           "ERR_SEARCH_BUDGET")
  number <- function(x) {
    .p_check(length(x)==1L && (is.numeric(x)||is.character(x)) && !is.logical(x),"ERR_SEARCH_BUDGET")
    n <- suppressWarnings(as.numeric(x))
    .p_check(is.finite(n) && n>=0,"ERR_SEARCH_BUDGET")
    n
  }
  limit <- if ("node_limit" %in% names(search)) number(search$node_limit) else Inf
  if (is.finite(limit)) .p_check(is.numeric(search$node_limit) && limit==floor(limit),"ERR_SEARCH_BUDGET")
  end <- if ("time_limit_seconds" %in% names(search))
    proc.time()[["elapsed"]]+number(search$time_limit_seconds) else Inf
  list(limit=limit,end=end)
}

.c_bounded_lots <- function(models,weights,info,budget,stochastic) {
  states <- names(models)
  n <- nrow(models[[1L]]$index)
  if(any(vapply(models,function(m) m$impossible,FALSE))) return(list(status="INFEASIBLE",
    code="ERR_NO_FEASIBLE_LOT_PLAN",search=list(termination="MODEL_INFEASIBLE",nodes=0,
    optimal=FALSE,objective_lower_bound=NULL,incumbent_cost=NULL,absolute_gap=NULL)))
  positions <- new.env(hash=TRUE,parent=emptyenv())
  maximum <- numeric()
  keys <- list()
  lower <- .q(0)
  for (s in states) {
    m <- models[[s]]
    projection <- integer(length(m$controls))
    for (j in seq_len(ncol(m$controls))) for (t in seq_len(n)) {
      # JSON array encoding distinguishes arbitrary item and information labels.
      key <- as.character(jsonlite::toJSON(list(j,t,info[[s]][[t]]),auto_unbox=TRUE))
      i <- positions[[key]]
      if (is.null(i)) {
        i <- length(maximum)+1L
        positions[[key]] <- i
        maximum[i] <- m$control_max[t,j]
      }
      maximum[i] <- min(maximum[i],m$control_max[t,j])
      projection[(j-1L)*n+t] <- i
    }
    keys[[s]] <- projection
    lower <- .q_plus(lower,.q_mul(weights[[s]],.q(.p_txt(m$cost_floor))))
  }
  best <- incumbent <- NULL
  visited <- depth <- 0
  decisions <- numeric(length(maximum))
  repeat {
    if (proc.time()[["elapsed"]]>=budget$end) {stop_reason <- "TIME_LIMIT";break}
    if (visited>=budget$limit) {stop_reason <- "NODE_LIMIT";break}
    visited <- visited+1
    if (depth<length(maximum)) {
      depth <- depth+1
      decisions[depth] <- 0
      next
    }
    plans <- list()
    total <- .q(0)
    timed_out <- FALSE
    for (s in states) {
      if(proc.time()[["elapsed"]]>=budget$end) {timed_out <- TRUE;break}
      m <- models[[s]]
      x <- m$candidate(decisions[keys[[s]]])
      if (is.null(x)) break
      total <- .q_plus(total,.q_mul(weights[[s]],.q(.p_txt(.p_limit(sum(x*m$coefs))))))
      plans[[s]] <- x
    }
    if(timed_out) {stop_reason <- "TIME_LIMIT";break}
    if (length(plans)==length(states) && (is.null(best) || .q_cmp(total,best)<0)) {
      best <- total
      incumbent <- plans
      if (.q_cmp(best,lower)==0) {stop_reason <- "BOUND_MATCH";break}
    }
    while (depth>0 && decisions[depth]>=maximum[depth]) depth <- depth-1
    if (depth==0) {stop_reason <- "EXHAUSTED";break}
    decisions[depth] <- decisions[depth]+1
  }
  exhaustive <- stop_reason %in% c("EXHAUSTED","BOUND_MATCH")
  bound <- if (exhaustive) best else lower
  report <- list(termination=stop_reason,nodes=visited,optimal=exhaustive && !is.null(best),
                 objective_lower_bound=if(!is.null(bound)) .q_text(bound),
                 incumbent_cost=if(!is.null(best)) .q_text(best),
                 absolute_gap=if(!is.null(best)) .q_text(.q_plus(best,.q_mul(.q(-1),bound))))
  if (is.null(incumbent)) return(list(status=if(exhaustive) "INFEASIBLE" else "NOT_SOLVED",
     code=if(exhaustive) "ERR_NO_FEASIBLE_LOT_PLAN" else "ERR_NO_INCUMBENT",search=report))
  out <- lapply(states,function(s) models[[s]]$replay(incumbent[[s]]))
  names(out) <- states
  checked <- Reduce(.q_plus,Map(function(w,p) .q_mul(w,.q(p$total_cost)),weights,out),init=.q(0))
  .p_check(.q_cmp(checked,best)==0,"ERR_SOLUTION_CHECK")
  if (stochastic) {
    policy <- lapply(seq_len(n),function(t) {
      groups <- split(states,vapply(info[states],function(v) v[[t]],""))
      lapply(groups,function(group) {
        amounts <- lapply(group,function(s) lapply(out[[s]]$production,"[[",t))
        .p_check(all(vapply(amounts,identical,TRUE,amounts[[1L]])),"ERR_RECOURSE_CHECK")
        amounts[[1L]]
      })
    })
    value <- list(scenarios=out,expected_cost=.q_text(best),
                  policy=stats::setNames(policy,as.character(seq_len(n)-1L)))
    if(models[[1]]$flex) {
      nodes <- matrix(unlist(info[states],use.names=FALSE),nrow=n,ncol=length(states))
      value$purchase_policy <- .c_purchase_policy(out,nodes)
    }
  } else value <- out[[1L]]
  if (!exhaustive) {value$status <- "FEASIBLE";value$code <- "ERR_SEARCH_LIMIT"}
  value$search <- report
  value
}
