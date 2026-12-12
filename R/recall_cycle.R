# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.rec_map <- function() stats::setNames(list(), character())
.rec_zero <- function(x) if (is.null(x)) 0L else x
.rec_ref <- function(x) {
  if (is.character(x)) { id <- .p_id(x); generation <- "" } else {
    .p_check(is.list(x) && setequal(names(x),c("id","generation")),"ERR_RECALL_IDENTITY")
    id <- .p_id(x$id); generation <- .p_id(x$generation)
  }
  paste0(nchar(id),":",id,generation)
}

.rec_ledger <- function(x, rows, assets, observed_dispositions=NULL) {
  observed <- !is.null(observed_dispositions)
  cfg <- x$restoration
  horizon <- .p_day(cfg$horizon_day)
  if (observed) horizon <- min(horizon,.p_day(x$as_of))
  stock <- .rec_map()
  for (team in x$teams) for (m in names(team$spares))
    stock[[m]] <- .rec_zero(stock[[m]])+.p_day(team$spares[[m]])
  opening <- stock
  state <- stats::setNames(as.list(rep("installed",length(assets))),assets)
  if (!length(state)) state <- .rec_map()
  movements <- payments <- pending <- list()
  costs <- paid <- bank_postings <- list(); replenished <- character()
  cost <- carbon <- .q(0)
  records <- .p_named(rows)
  phases <- c("exchange","returned","repair","release","scrap","new_receipt")
  if (observed) phases <- c(phases,"payment")
  kinds <- vapply(records,function(r) .p_id(r$kind),"")
  .p_check(all(kinds %in% phases),"ERR_RECALL_EVENT")
  times <- vapply(records,function(r) .p_day(r$day),integer(1))
  ordered <- if(length(records)) names(records)[order(times,match(kinds,phases),names(records),method="radix")] else character()
  predecessors <- list(exchange="installed",returned="in_transit",repair="quarantine",
                       release=c("in_repair","quarantine"),scrap=c("quarantine","in_repair"))
  successors <- c(exchange="in_transit",returned="quarantine",repair="in_repair",release="released",scrap="scrapped")
  for (key in ordered) {
    r <- records[[key]]; t <- .p_day(r$day); kind <- r$kind; a <- r$asset
    if(t>horizon) next
    .p_check(a %in% names(state),"ERR_RECALL_IDENTITY")
    material <- .p_id(cfg$units[[a]]$material)
    if (kind=="payment") {
      cause <- .p_id(r$for_event); amount <- .q_nonnegative(r$amount)
      .p_check(cause %in% names(costs) && identical(records[[cause]]$asset,a),"ERR_RECALL_PAYMENT")
      currency <- if("currency" %in% names(r)) r$currency else cfg$currency
      .p_check(identical(currency,cfg$currency),"ERR_RECALL_CURRENCY")
      posting <- if("transaction_id" %in% names(r)) .p_id(r$transaction_id) else key
      signature <- list(asset=a,cause=cause,day=t,amount=.q_text(amount))
      if(!is.null(bank_postings[[posting]])) {
        .p_check(identical(bank_postings[[posting]],signature),"ERR_RECALL_PAYMENT_CONFLICT")
        next
      }
      bank_postings[[posting]] <- signature
      prior <- if(is.null(paid[[cause]])) .q(0) else paid[[cause]]
      paid[[cause]] <- .q_plus(prior,amount)
      .p_check(.q_cmp(paid[[cause]],costs[[cause]])<=0,"ERR_RECALL_PAYMENT")
      payments[[length(payments)+1L]] <- list(id=posting,day=t,amount=.q_text(.q_plus(.q(0),amount,-1)))
      next
    }
    count <- if("qty" %in% names(r)) .q_nonnegative(r$qty) else .q(1)
    .p_check(.q_cmp(count,.q(1))==0,"ERR_RECALL_QUANTITY")
    if(observed && kind %in% c("repair","scrap","release")) {
      decision <- observed_dispositions[[cfg$units[[a]]$item]]
      route <- decision$disposition
      admissible <- if(kind=="release") c("repair","reuse") else kind
      if(!identical(decision$status,"OK") || !isTRUE(route %in% admissible)) {
        pending <- c(pending,list(key))
        next
      }
      if(kind=="release" && route=="repair" && isTRUE(r$qualified))
        .p_check(state[[a]]=="in_repair","ERR_RECALL_CUSTODY")
    }
    if (kind %in% c("release","new_receipt") && !isTRUE(r$qualified)) {
      pending <- c(pending,list(key)); next
    }
    if (kind=="new_receipt") {
      .p_check(!a %in% replenished && state[[a]]!="installed","ERR_RECALL_CUSTODY")
      replenished <- c(replenished,a)
    } else {
      .p_check(state[[a]] %in% predecessors[[kind]],"ERR_RECALL_CUSTODY")
      state[[a]] <- unname(successors[[kind]])
    }
    if(kind=="exchange") {
      kit <- if(!observed) x$asset_jobs[[a]]$spares_required else if("withdrawals" %in% names(r))
        r$withdrawals else stats::setNames(list(1),material)
      .p_check(!is.null(kit[[material]]) && .q_cmp(.q_nonnegative(kit[[material]]),.q(1))==0,"ERR_RECALL_SWAP_MATERIAL")
      amounts <- .p_map(kit,function(v) {
        q <- .q_nonnegative(v)
        .p_check(q[2L]==1,"ERR_RECALL_QUANTITY")
        .p_day(unname(q[1L]))
      })
      for(part in names(amounts)) {
        stock[[part]] <- .rec_zero(stock[[part]]) - amounts[[part]]
        .p_check(stock[[part]]>=0,"ERR_RECALL_STOCK")
      }
    } else if(kind %in% c("release","new_receipt"))
      stock[[material]] <- .rec_zero(stock[[material]])+1L
    rate <- cfg$effects[[kind]]
    amount <- .q_nonnegative(rate$unit_cost); impact <- .q_nonnegative(rate$kg_co2e)
    cost <- .q_plus(cost,amount); carbon <- .q_plus(carbon,impact); costs[[key]] <- amount
    if(!observed && t+.p_day(rate$payment_lag)<=horizon)
      payments[[length(payments)+1L]] <- list(id=key,day=t+.p_day(rate$payment_lag),amount=.q_text(.q_plus(.q(0),amount,-1)))
    movements[[length(movements)+1L]] <- list(id=key,asset=a,material=material,day=t,kind=kind,qty=1L,
                                             serviceable=.rec_zero(stock[[material]]))
  }
  if(length(payments)) payments <- payments[order(vapply(payments,function(r) r$day,0),vapply(payments,function(r) r$id,""),method="radix")]
  cash <- .wf_cash(cfg,payments)
  settled <- Reduce(function(v,p) .q_plus(v,.q(p$amount),-1),payments,init=.q(0))
  list(settled_amount=.q_text(settled),outstanding_amount=.q_text(.q_plus(cost,settled,-1)),
       movements=movements,opening_serviceable=opening,ending_serviceable=stock,core_state=state,
       exchanges=sum(unlist(state,use.names=FALSE)!="installed"),cost=.q_text(cost),kg_co2e=.q_text(carbon),
       cash=cash,payments=payments,pending_evidence=pending)
}

.rec_scenario <- function(x,assets,dispositions) {
  cfg <- x$restoration; jobs <- x$asset_jobs; units <- cfg$units; issues <- .rec_map()
  for (a in assets) {
    u <- units[[a]]; job <- jobs[[a]]
    if(is.null(job) || is.null(u) || is.null(u$access)) issues[[a]] <- "EVIDENCE_MISSING"
    else if(!isTRUE(u$access)) {
      .p_check(identical(u$access,FALSE),"ERR_RECALL_ACCESS"); issues[[a]] <- "ACCESS_DENIED"
    } else {
      facts <- u$evidence
      facts$access <- TRUE
      gates <- lapply(job$required_evidence,function(k) facts[[.p_id(k)]])
      .p_check(all(vapply(gates,function(v) is.null(v) || identical(v,TRUE) || identical(v,FALSE),TRUE)),"ERR_RECALL_ACCESS")
      if(any(vapply(gates,identical,TRUE,FALSE))) issues[[a]] <- "PREREQUISITE_DENIED"
      else if(any(vapply(gates,is.null,TRUE))) issues[[a]] <- "EVIDENCE_MISSING"
      .p_check(.q_cmp(.q_nonnegative(.rec_zero(job$spares_required[[u$material]])),.q(1))==0,"ERR_RECALL_SWAP_MATERIAL")
    }
  }
  ready <- setdiff(assets,names(issues)); rows <- list()
  if(length(ready)) {
    result <- service_dispatch(unname(jobs[ready]),x$teams,x$travel_time,x$distance)
    if(result$status!="OK") return(list(status=result$status,code=result$value$code,assets=as.list(assets),issues=issues))
    plan <- result$value
  } else plan <- list(routes=.rec_map(),finish_days=.rec_map())
  for (a in ready) {
    u <- units[[a]]; finish <- plan$finish_days[[jobs[[a]]$id]]
    move <- function(kind,t,qualified=FALSE) list(id=paste(a,kind,sep="/"),asset=a,kind=kind,day=t,qualified=qualified)
    arrival <- finish+.p_day(u$return_lag)
    rows <- c(rows,list(move("exchange",finish),move("returned",arrival)))
    route <- dispositions[[u$item]]
    disposition <- if(identical(route$status,"OK")) route$disposition else ""
    if(disposition %in% c("repair","reuse")) {
      t <- arrival
      if(disposition=="repair") { t <- t+.p_day(u$repair_lag); rows <- c(rows,list(move("repair",t))) }
      if(isTRUE(u$release_qualified)) rows <- c(rows,list(move("release",t+.p_day(u$release_lag),TRUE)))
      else issues[[a]] <- "RELEASE_UNCONFIRMED"
    } else if(identical(disposition,"scrap")) rows <- c(rows,list(move("scrap",arrival+.p_day(u$release_lag))))
    else issues[[a]] <- if(identical(route$status,"BLOCK")) "DISPOSITION_BLOCKED" else "DISPOSITION_UNCONFIRMED"
    if(!is.null(u$new_receipt_lag)) {
      if(isTRUE(u$new_receipt_qualified)) rows <- c(rows,list(move("new_receipt",finish+.p_day(u$new_receipt_lag),TRUE)))
      else if(is.null(issues[[a]])) issues[[a]] <- "SUPPLY_UNCONFIRMED"
    }
  }
  status <- if(!length(issues)) "OK" else if(any(unlist(issues) %in% c("ACCESS_DENIED","DISPOSITION_BLOCKED","PREREQUISITE_DENIED"))) "BLOCK" else "UNDETERMINED"
  c(list(status=status,assets=as.list(assets),issues=issues,routes=plan$routes,finish_days=plan$finish_days),
    .rec_ledger(x,rows,ready))
}

.rec_restoration <- function(x) {
  cfg <- x$restoration; known <- .p_day(x$known_at); at <- .p_day(x$as_of)
  trace <- .wf_value(service_trace_recall(x$events,x$affected,at,known))
  lots <- vapply(trace$lots,.rec_ref,""); direct <- vapply(trace$assets,.rec_ref,"")
  roster <- .p_sort(names(x$asset_lots)); refs <- vapply(roster,function(a) {
    ref <- x$asset_identities[[a]]; .rec_ref(if(is.null(ref)) a else ref)
  },"")
  .p_check(!anyDuplicated(refs),"ERR_RECALL_IDENTITY")
  selected <- roster[(refs %in% direct) | vapply(x$asset_lots[roster],.rec_ref,"") %in% lots]
  unlisted <- unname(trace$assets[!direct %in% refs]); items <- .p_named(x$items)
  dispositions <- .wf_value(service_return_disposition(x$items,x$options,at))$items
  assigned <- list()
  for(a in roster) if(!is.null(cfg$units[[a]])) {
    id <- .p_id(cfg$units[[a]]$item); ref <- x$item_identities[[id]]
    assigned[[id]] <- .rec_zero(assigned[[id]])+1L
    .p_check(id %in% names(items) && identical(.rec_ref(if(is.null(ref)) id else ref),.rec_ref(x$asset_lots[[a]])),"ERR_RECALL_ITEM")
  }
  for(id in names(assigned)) .p_check(.q_cmp(.q(assigned[[id]]),.q_nonnegative(items[[id]]$qty))<=0,"ERR_RECALL_ITEM_QUANTITY")
  seeds <- vapply(x$affected,.rec_ref,"")
  direct_only <- roster[(refs %in% seeds) | vapply(x$asset_lots[roster],.rec_ref,"") %in% seeds]
  serial_list <- .rec_scenario(x,direct_only,dispositions)
  selective <- .rec_scenario(x,selected,dispositions); blanket <- .rec_scenario(x,roster,dispositions)
  observations <- Filter(function(r) .p_day(r$day)<=at && .p_day(r$known_day)<=known,cfg$observations)
  .p_check(all(vapply(observations,function(r) .p_day(r$known_day)>=.p_day(r$day),TRUE)),"ERR_RECALL_OBSERVATION_DATE")
  actual <- .rec_ledger(x,observations,roster,dispositions)
  actual$status <- if(length(actual$pending_evidence)) "UNDETERMINED" else "OK"
  comparable <- isTRUE(cfg$population_complete) && !length(trace$coverage_gaps) && !length(unlisted) &&
                selective$status=="OK" && blanket$status=="OK"
  delta <- NULL
  if(comparable) {
    difference <- function(a,b) .q_text(.q_plus(.q(a),.q(b),-1))
    delta <- list(cost=difference(selective$cost,blanket$cost),kg_co2e=difference(selective$kg_co2e,blanket$kg_co2e),
                  peak_funding=difference(selective$cash$peak_funding,blanket$cash$peak_funding),
                  exchanges=selective$exchanges-blanket$exchanges)
  }
  status <- if(selective$status!="OK") selective$status else if(comparable) "OK" else "UNDETERMINED"
  list(status=status,affected_assets=as.list(selected),coverage_gaps=trace$coverage_gaps,unmapped_assets=unlisted,
       dispositions=dispositions,selective=selective,blanket=blanket,serial_list_only=serial_list,
       missed_by_serial_list=as.list(setdiff(selected,direct_only)),observed=actual,selective_minus_blanket=delta)
}
