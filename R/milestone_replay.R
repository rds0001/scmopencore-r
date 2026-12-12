# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.miles_schedule <- function(jobs,caps,gates,submitted) {
  .p_check(length(caps)>0 && length(caps[[1L]])>0)
  h <- length(caps[[1L]]); cap <- .p_map(caps,function(x) .c_vec(x,h))
  ids <- .p_sort(names(jobs)); ops <- list(); aux <- ids
  ready <- duration <- lags <- loads <- stats::setNames(list(),character())
  if(!is.null(submitted)) .p_check(setequal(names(submitted),ids) && !anyDuplicated(names(submitted)),"ERR_PLAN_COVERAGE")
  for(k in ids) {
    r <- jobs[[k]]; needed <- vapply(r$gates,.p_id,"")
    if(any(vapply(needed,function(g) is.null(gates[[g]]),TRUE))) return(list(status="UNDETERMINED",code="ERR_MISSING_PREREQUISITE"))
    ready[[k]] <- max(c(if(is.null(r$ready_day)) 0 else .p_day(r$ready_day),vapply(gates[needed],.p_day,0L)))
    duration[[k]] <- .p_day(r$duration);.p_check(duration[[k]]>0)
    loads[k] <- list(.p_map(r$loads,.p_dec));.p_check(all(names(loads[[k]]) %in% names(cap)),"ERR_UNKNOWN_RESOURCE")
    pred <- unname(vapply(r$predecessors,.p_id,""));.p_check(!anyDuplicated(pred) && all(pred %in% ids) && all(names(r$lags) %in% pred),"ERR_PRECEDENCE_LAG")
    delay <- stats::setNames(lapply(pred,function(p) if(is.null(r$lags[[p]])) 0L else .p_day(r$lags[[p]])),pred)
    lags[k] <- list(delay); links <- list()
    for(p in pred) {
      key <- p
      if(delay[[p]]>0L) {
        key <- paste0('_wait_',length(aux)); while(key %in% aux) key <- paste0(key,'w');aux <- c(aux,key)
        ops[[length(ops)+1L]] <- list(id=key,ready_day=0,predecessors=list(p),modes=list(list(id='wait',duration=delay[[p]],loads=list())))
      }
      links[[length(links)+1L]] <- key
    }
    ops[[length(ops)+1L]] <- list(id=k,ready_day=ready[[k]],latest_finish=r$latest_finish,fixed_start=r$fixed_start,
        predecessors=links,modes=list(list(id='work',duration=duration[[k]],loads=r$loads)))
  }
  if(is.null(submitted)) {
    solved <- .c_calendar(ops,caps)
    if(!is.null(solved$status) && solved$status!='OK') return(solved)
    starts <- lapply(solved$schedule[ids],`[[`,'start')
  } else starts <- lapply(submitted[ids],.p_day)
  finish <- Map(`+`,starts,duration[ids]); usage <- lapply(cap,function(x) numeric(h)); bad <- list()
  for(k in ids) {
    t <- starts[[k]];r <- jobs[[k]]; e <- finish[[k]]; latest <- if(is.null(r$latest_finish)) h else .p_day(r$latest_finish)
    if(t<ready[[k]] || e>min(h,latest)) bad[[length(bad)+1L]] <- list(kind='window',job=k)
    if(!is.null(r$fixed_start) && t!=.p_day(r$fixed_start)) bad[[length(bad)+1L]] <- list(kind='fixed_start',job=k)
    for(p in .p_sort(names(lags[[k]]))) if(t<finish[[p]]+lags[[k]][[p]]) bad[[length(bad)+1L]] <- list(kind='precedence',job=k,predecessor=p)
    if(t<h) for(res in names(loads[[k]])) {
      slots <- (t+1L):min(e,h);usage[[res]][slots] <- usage[[res]][slots]+loads[[k]][[res]]
    }
  }
  for(res in .p_sort(names(cap))) for(i in which(usage[[res]]>cap[[res]])) bad[[length(bad)+1L]] <- list(kind='capacity',resource=res,day=i-1L)
  list(status=if(length(bad)) 'VIOLATION' else 'OK',basis=if(is.null(submitted)) 'minimum_makespan' else 'supplied',starts=starts,finishes=finish,
       resource_used=lapply(usage,function(x) as.list(vapply(x,.p_txt,''))),violations=bad)
}

.miles_achieved <- function(row) {
  facts <- Filter(Negate(is.null),list(row$achieved_day,row$accepted_day))
  dates <- unique(vapply(facts,.p_day,0L))
  .p_check(length(dates)<=1L,"ERR_ACCEPTANCE_BASIS")
  if(length(dates)) dates[[1L]]
}

.miles_evaluate <- function(jobs,revised,milestones,calendar) {
  capacities <- calendar$capacities;gates <- calendar$prerequisites
  nextcap <- if(is.null(calendar$revised_capacities)) capacities else calendar$revised_capacities
  nextg <- if(is.null(calendar$revised_prerequisites)) gates else calendar$revised_prerequisites
  both <- list(original=.miles_schedule(jobs,capacities,gates,calendar$original_starts),
               revised=.miles_schedule(revised,nextcap,nextg,calendar$revised_starts))
  for(plan in both) if(plan$status!='OK') return(list(status=plan$status,code=if(is.null(plan$code)) 'ERR_PROJECT_PLAN_REPLAY' else plan$code,plans=both,milestones=list()))
  rows <- .p_named(milestones);out <- list();pending <- FALSE
  for(k in .p_sort(names(rows))) {
    r <- rows[[k]];ids <- vapply(r$requires,.p_id,'');.p_check(length(ids)>0 && all(ids %in% names(jobs)))
    amount <- .q_nonnegative(r$amount);lag <- .p_day(r$payment_lag);a <- r$acceptance_days
    .p_check(is.null(a) || setequal(names(a),names(both)),"ERR_ACCEPTANCE_BASIS")
    complete <- lapply(both,function(p) max(unlist(p$finishes[ids]))); trigger <- wait <- paid <- list()
    actual <- .miles_achieved(r)
    for(side in names(both)) {
      g <- if(is.null(a)) 0 else a[[side]];t <- if(!is.null(g)) max(complete[[side]],.p_day(g))
      if(!is.null(actual)) t <- actual
      trigger[side] <- list(t);wait[side] <- list(if(is.null(actual) && !is.null(t)) t-complete[[side]]);paid[side] <- list(if(!is.null(t)) t+lag)
    }
    unknown <- any(vapply(trigger,is.null,TRUE));pending <- pending || unknown;d <- if(!unknown) trigger$revised-trigger$original
    ans <- list(id=k,amount=.q_text(amount),original_day=trigger$original,revised_day=trigger$revised,change_days=d,
      original_payment_day=paid$original,payment_day=paid$revised,payment_shift=d,original_complete_day=complete$original,revised_complete_day=complete$revised,acceptance_wait=wait)
    if(!is.null(r$daily_penalty) || !is.null(r$due_day)) {
      rate <- .q_nonnegative(r$daily_penalty);due <- .p_day(r$due_day)
      ans$penalty <- lapply(trigger,function(t) if(!is.null(t)) .q_text(.q_mul(rate,.q(max(0,t-due)))))
    }
    out[[length(out)+1L]] <- ans
  }
  list(status=if(pending) 'UNDETERMINED' else 'OK',milestones=out,plans=both)
}
