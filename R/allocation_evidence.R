# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.a_split <- function(supply,orders,evidence,model_instance,node_limit) {
  rows <- .p_named(orders);required <- lapply(rows,function(r) .p_map(r$requirements,.p_dec))
  given <- lapply(required,function(m) lapply(m,function(q) 0))
  for(r in .p_named(evidence)) {
    k <- .p_id(r$order);qty <- .p_map(r$quantities,.p_dec)
    .p_check(k %in% names(rows) && length(qty)>0 && all(names(qty) %in% names(required[[k]])),"ERR_SPLIT_DELIVERY")
    for(m in names(qty)) {
      q <- qty[[m]]
      .p_check(q>0 && given[[k]][[m]]+q<=required[[k]][[m]],"ERR_SPLIT_DELIVERY")
      given[[k]][[m]] <- given[[k]][[m]]+q
    }
  }
  remaining <- required
  for(k in names(rows)) {
    for(m in names(required[[k]])) remaining[[k]][[m]] <- required[[k]][[m]]-given[[k]][[m]]
    rows[[k]]$requirements <- lapply(remaining[[k]],.p_txt)
    if(all(unlist(remaining[[k]])==0)) rows[[k]]$mandatory <- TRUE
  }
  z <- allocation_optimize(supply,unname(rows),model_instance=model_instance,node_limit=node_limit)
  out <- z$value
  if("selected" %in% names(out)) {
    picked <- unlist(out$selected,use.names=FALSE)
    out$completion <- lapply(rows,function(r) {
      k <- r$id;ok <- k %in% picked
      list(previously_delivered=lapply(given[[k]],.p_txt),now_allocated=lapply(remaining[[k]],function(q) .p_txt(if(ok) q else 0)),
           outstanding=lapply(remaining[[k]],function(q) .p_txt(if(ok) 0 else q)),complete=ok)
    })
  }
  if(z$status!="OK") out$status <- z$status
  out
}

.a_otif <- function(original,proposed,evidence) {
  cut <- .p_day(evidence$as_of_day);through <- .p_day(evidence$complete_through_day)
  need <- .p_map(evidence$required_quantity,.p_dec)
  .p_check(through<=cut && setequal(names(need),names(original)) && all(unlist(need)>0),"ERR_OTIF_EVIDENCE")
  events <- list()
  for(r in .p_named(evidence$shipments)) {
    k <- .p_id(r$order);day <- .p_day(r$day);known <- .p_day(r$known_day);q <- .p_dec(r$quantity)
    .p_check(k %in% names(need) && day<=known && q>0,"ERR_OTIF_EVIDENCE")
    if(known<=cut) events[[k]] <- rbind(events[[k]],c(day,q))
  }
  score <- function(promise) {
    counts <- stats::setNames(numeric(5),c("passed","failed","pending","unknown","withdrawn"))
    rows <- stats::setNames(list(),character())
    for(k in .p_sort(names(original))) {
      date <- promise[[k]];ev <- events[[k]];qty <- 0
      if(!is.null(date) && !is.null(ev)) qty <- sum(ev[ev[,1]<=date,2])
      state <- if(is.null(date)) "withdrawn" else if(date>cut) "pending" else if(qty>=need[[k]]) "passed" else if(date<=through) "failed" else "unknown"
      counts[state] <- counts[state]+1
      rows[[k]] <- list(promise_day=date,delivered_by_promise=.p_txt(qty),required=.p_txt(need[[k]]),state=state)
    }
    n <- unname(counts["passed"]+counts["failed"])
    c(as.list(counts),list(evaluated=n,rate_fraction=if(n) list(numerator=unname(counts["passed"]),denominator=n) else NULL,orders=rows))
  }
  list(as_of_day=cut,complete_through_day=through,original=score(original),revised=if(is.null(proposed)) NULL else score(proposed))
}
