# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.variant_bind <- function(variants,basis) {
  fields <- c('request_id','quantity_unit','currency','emissions_unit')
  common <- unname(vapply(fields,function(f) .p_id(basis[[f]]),''));target <- .q_nonnegative(basis$required_qty);.p_check(target[1]>0)
  opening <- .q(basis$opening_cash);axes <- c('finish_day','cost','contribution','peak_funding','emissions')
  horizon <- basis$service_horizon_days
  if (!is.null(horizon)) .p_check(.p_day(horizon)>0)
  limits <- intersect(c("max_finish_day","max_cost","max_peak_funding","max_emissions","min_contribution"),names(basis))
  conditional <- list()
  rows <- .p_named(variants); evidence <- reasons <- stats::setNames(list(),character())
  for(k in .p_sort(names(rows))) {
    v <- rows[[k]]
    if(!all(vapply(c('qualified','equivalent','complete'),function(f) isTRUE(v[[f]]),TRUE))) next
    plan <- v$plan;pid <- .p_id(plan$id)
    if(!isTRUE(all.equal(plan$service_horizon_days,horizon)) || !all(vapply(seq_along(fields),function(j) identical(plan[[fields[j]]],common[j]),TRUE))) {
      rows[[k]]$equivalent <- FALSE;reasons[[k]] <- 'PLAN_BASIS_MISMATCH';next
    }
    parts <- .p_named(plan$deliveries);tokens <- c('SCM-DELIVERY-1',common,k,pid)
    if (!is.null(horizon)) tokens <- c(tokens,"service_horizon_days",as.character(horizon))
    missing_carbon <- any(vapply(parts,function(part) is.null(part$unit_emissions),FALSE))
    q <- cost <- revenue <- carbon <- .q(0);finish <- 0L;cash <- list();alloc <- list()
    for(id in .p_sort(names(parts))) {
      r <- parts[[id]];m <- .p_id(r$resource);n <- .q_nonnegative(r$qty);s <- .p_day(r$start);e <- .p_day(r$finish)
      .p_check(n[1]>0 && s<e,'ERR_PLAN_DELIVERY');q <- .q_plus(q,n);finish <- max(finish,e)
      tokens <- c(tokens,id,m,.q_text(n),as.character(s),as.character(e))
      cst <- .q_mul(n,.q_nonnegative(r$unit_cost));rev <- .q_mul(n,.q_nonnegative(r$unit_revenue))
      cost <- .q_plus(cost,cst);revenue <- .q_plus(revenue,rev)
      if (!is.null(r$unit_emissions)) carbon <- .q_plus(carbon,.q_mul(n,.q_nonnegative(r$unit_emissions)))
      for(f in c('payment_day','collection_day')) {
        date <- as.character(.p_day(r[[f]]));old <- if(is.null(cash[[date]])) .q(0) else cash[[date]]
        cash[[date]] <- if(f=='payment_day') .q_plus(old,cst,-1) else .q_plus(old,rev)
      }
      alloc[[length(alloc)+1L]] <- list(id=id,resource=m,qty=.q_text(n),start=s,finish=e)
    }
    if(.q_cmp(q,target)!=0L) {rows[[k]]$complete <- FALSE;reasons[[k]] <- 'PLAN_QUANTITY_MISMATCH';next}
    raw <- paste0(nchar(enc2utf8(tokens),type='bytes'),':',enc2utf8(tokens),collapse='')
    hash <- digest::digest(enc2utf8(raw),algo='sha256',serialize=FALSE)
    pins <- v$axis_plan_sha256;.p_check(!length(pins) || (length(names(pins))==length(pins) && all(names(pins) %in% axes)),'ERR_AXIS_REFERENCE')
    if(any(vapply(pins,function(p) !identical(p,hash),TRUE))) {rows[[k]]$complete <- FALSE;reasons[[k]] <- 'AXIS_PLAN_MISMATCH';next}
    rows[[k]]$finish_day <- finish;rows[[k]]$cost <- .q_text(cost);rows[[k]]$emissions <- if (!missing_carbon) .q_text(carbon)
    if(any(vapply(c('finish_day','cost','emissions'),function(f) !is.null(rows[[k]][[f]]) && !is.null(v[[f]]) && .q_cmp(.q(v[[f]]),.q(rows[[k]][[f]]))!=0L,TRUE))) {
      rows[[k]]$complete <- FALSE;reasons[[k]] <- 'AXIS_VALUE_MISMATCH';next
    }
    balance <- low <- opening;trace <- list()
    for(t in sort(as.integer(names(cash)))) {
      flow <- cash[[as.character(t)]];balance <- .q_plus(balance,flow);if(.q_cmp(balance,low)<0L) low <- balance
      trace[[length(trace)+1L]] <- list(day=t,flow=.q_text(flow),balance=.q_text(balance))
    }
    evidence[[k]] <- list(plan_id=pid,plan_sha256=hash,axis_plan_sha256=stats::setNames(as.list(rep(hash,length(axes))),axes),deliveries=alloc,
      qty=.q_text(q),finish_day=finish,cost=.q_text(cost),emissions=if (!missing_carbon) .q_text(carbon),contribution=.q_text(.q_plus(revenue,cost,-1)),
      peak_funding=if(low[1]<0) .q_text(.q_plus(.q(0),low,-1)) else '0',cash_trace=trace)
    for (name in limits) {
      if (missing_carbon && name=="max_emissions") next
      comparison <- .q_cmp(.q(evidence[[k]][[substring(name,5L)]]),.q(basis[[name]]))
      if (if (startsWith(name,"min_")) comparison<0 else comparison>0) {
        rows[[k]]$complete <- FALSE
        reasons[[k]] <- paste0("LIMIT_",toupper(name))
        break
      }
    }
    if (missing_carbon && is.null(reasons[[k]])) {
      rows[[k]]$complete <- FALSE
      conditional[[length(conditional)+1L]] <- k
      reasons[[k]] <- "MISSING_EMISSIONS"
    }
  }
  list(rows=unname(rows),extra=list(plan_evidence=evidence,exclusion_reasons=reasons,conditional=conditional))
}
