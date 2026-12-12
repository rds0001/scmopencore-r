# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.ec_default <- function(x, default) if (is.null(x)) default else x
.ec_product <- function(q, price) .p_ratio(q, price, 1e6)
.ec_empty <- function() stats::setNames(list(),character())

.ec_orders <- function(rows,at) {
  lapply(.p_named(rows),function(r) {
    m <- .p_id(r$material)
    receipt <- .p_day(r$receipt_day)
    payment <- .p_day(r$payment_day)
    qty <- .p_dec(r$qty)
    price <- .p_dec(r$unit_price)
    .p_check(qty>0 && min(receipt,payment)>=at,"ERR_CHANGE_PURCHASE")
    prepaid <- .p_dec(.ec_default(r$prepaid_per_unit,0))
    .p_check(prepaid<=price,"ERR_CHANGE_PURCHASE")
    due <- price-prepaid
    refund <- 0
    choices <- c(cancelled=Inf,returned=Inf,committed_surplus=due)
    fee <- credit <- 0
    return_day <- receipt
    if ("cancel_until" %in% names(r)) {
      fee <- .p_dec(.ec_default(r$cancel_fee_per_unit,0))
      refund <- .p_dec(.ec_default(r$cancel_refund_per_unit,0))
      .p_check(refund<=prepaid,"ERR_CHANGE_PURCHASE")
      if (at<=.p_day(r$cancel_until)) choices["cancelled"] <- fee-refund
    } else .p_check(!any(c("cancel_fee_per_unit","cancel_refund_per_unit") %in% names(r)),"ERR_CHANGE_PURCHASE")
    if ("return_until" %in% names(r)) {
      credit <- .p_dec(r$return_credit_per_unit)
      return_day <- .p_day(.ec_default(r$return_day,receipt))
      .p_check(return_day>=receipt && credit<=price,"ERR_CHANGE_PURCHASE")
      if (credit>0 && return_day<=.p_day(r$return_until)) choices["returned"] <- due-credit
    } else .p_check(!any(c("return_credit_per_unit","return_day") %in% names(r)),"ERR_CHANGE_PURCHASE")
    list(material=m,qty=qty,due=due,prepaid=prepaid,receipt=receipt,payment=payment,fee=fee-refund,return_day=return_day,
         credit=credit,action=names(choices)[which.min(choices)],opportunity_cost=due-min(choices))
  })
}

.ec_work <- function(rows,approvals,at) {
  tasks <- .p_named(rows)
  needed <- character()
  predecessors <- lapply(tasks,function(r) {
    .p_id(r$kind)
    deps <- unname(vapply(r$predecessors,.p_id,""))
    .p_check(!anyDuplicated(deps) && all(deps %in% names(tasks)),"ERR_CHANGE_WORK")
    needed <<- union(needed,vapply(r$requires,.p_id,"",USE.NAMES=FALSE))
    .p_day(r$duration)
    .p_day(.ec_default(r$ready_day,at))
    .p_dec(r$cost)
    deps
  })
  order <- .p_topology(predecessors,"ERR_PROJECT_CYCLE")
  .p_check(all(vapply(approvals,function(v) is.null(v) || (is.logical(v) && length(v)==1L && !is.na(v)),TRUE)),
           "ERR_CHANGE_APPROVAL")
  blocked <- .p_sort(needed[vapply(needed,function(k) identical(approvals[[k]],FALSE),TRUE)])
  pending <- .p_sort(needed[vapply(needed,function(k) is.null(approvals[[k]]),TRUE)])
  if (length(blocked) || length(pending)) return(list(status=if(length(blocked)) "BLOCK" else "CONDITIONAL",
    code="ERR_CHANGE_APPROVAL",blocked_approvals=as.list(blocked),pending_approvals=as.list(pending)))
  calendar <- money <- .ec_empty()
  finish_day <- at
  for (id in order) {
    r <- tasks[[id]]
    start <- max(at,.ec_default(r$ready_day,at),vapply(predecessors[[id]],function(k) calendar[[k]]$finish_day,0))
    finish <- start+as.double(r$duration)
    pay <- .p_day(.ec_default(r$payment_day,finish))
    .p_check(pay>=at,"ERR_CHANGE_WORK")
    cost <- .p_dec(r$cost)
    calendar[[id]] <- list(kind=r$kind,start_day=start,finish_day=finish,cost=.p_txt(cost),payment_day=pay)
    key <- as.character(pay)
    money[[key]] <- .p_limit(.c_get(money,key)+cost)
    finish_day <- max(finish_day,finish)
  }
  list(schedule=calendar,cost_by_day=money,finish_day=finish_day)
}

.ec_execution <- function(old,new,stock,rules,x) {
  at <- .p_day(x$as_of)
  need_day <- .p_day(x$need_day)
  .p_check(need_day>=at,"ERR_CHANGE_DATE")
  .p_check("unit_costs" %in% names(x),"ERR_CHANGE_UNIT_COST")
  prices <- .p_map(x$unit_costs,.p_dec)
  installed <- .p_named(.ec_default(x$installed,list()))
  orders <- .ec_orders(.ec_default(x$purchase_orders,list()),at)
  work <- .ec_work(.ec_default(x$work,list()),.ec_default(x$approvals,list()),at)
  if (!is.null(work$status)) return(work)
  sunk <- .p_dec(.ec_default(x$prior_sunk_cost,0))
  totals <- list()
  for (r in installed) {
    m <- .p_id(r$material)
    qty <- .p_dec(r$qty)
    .p_check(qty>0 && (!"retain_approved" %in% names(r) || identical(r$retain_approved,TRUE) || identical(r$retain_approved,FALSE)),
             "ERR_CHANGE_INSTALLED")
    totals[[m]] <- .p_limit(.c_get(totals,m)+qty)
    sunk <- .p_limit(sunk+.ec_product(qty,.p_dec(.ec_default(r$unit_sunk_cost,0))))
  }
  .p_check(all(vapply(names(totals),function(m) totals[[m]]<=.c_get(old,m),TRUE)),"ERR_CHANGE_INSTALLED")

  snapshot <- function(requirements,revised) {
    need <- requirements
    loose <- stock
    assets <- retained <- purchases <- cash <- .ec_empty()
    stranded_value <- 0
    pay <- function(day,amount) {
      key <- as.character(day)
      cash[[key]] <<- .p_limit(.c_get(cash,key)+amount)
    }
    for (id in .p_sort(names(installed))) {
      r <- installed[[id]]
      m <- r$material
      qty <- .p_dec(r$qty)
      keep <- if(!revised || .ec_default(r$retain_approved,TRUE)) min(qty,.c_get(need,m)) else 0
      need[[m]] <- .c_get(need,m)-keep
      retained[[m]] <- .p_limit(.c_get(retained,m)+keep)
      remove <- if(revised) .p_dec(.ec_default(r$recover_qty,0)) else 0
      .p_check(remove<=qty-keep && (remove==0 || isTRUE(r$recovery_approved)),"ERR_CHANGE_RECOVERY")
      rate <- .p_dec(.ec_default(r$recovery_yield,1))
      .p_check(rate<=1e6,"ERR_CHANGE_RECOVERY")
      recovered <- .ec_product(remove,rate)
      loose[[m]] <- .p_limit(.c_get(loose,m)+recovered)
      pay(at,.ec_product(remove,.p_dec(.ec_default(r$recovery_unit_cost,0))))
      stranded_value <- .p_limit(stranded_value+.ec_product(qty-keep-recovered,.p_dec(.ec_default(r$unit_sunk_cost,0))))
      assets[[id]] <- list(retained=.p_txt(keep),recovered=.p_txt(recovered),
                           stranded=.p_txt(qty-keep-remove),recovery_loss=.p_txt(remove-recovered))
    }
    phy <- bom_change_impact(list(),lapply(need,.p_txt),lapply(loose,.p_txt),rules)
    .p_check(phy$status=="OK",phy$value$code)
    missing <- .p_map(phy$value$to_procure,.p_dec)
    reused <- .p_map(phy$value$reused,.p_dec)
    for (m in names(retained)) reused[[m]] <- .p_limit(.c_get(reused,m)+retained[[m]])
    conversions <- list()
    if (length(orders)) {
      remaining_po <- lapply(orders,"[[","qty")
      ids <- names(orders)[order(vapply(orders,"[[",0,"opportunity_cost"),vapply(orders,"[[",0,"receipt"),
                                names(orders),method="radix")]
      for (id in ids) {
        o <- orders[[id]]
        m <- o$material
        used <- if(o$receipt<=need_day) min(o$qty,.c_get(missing,m)) else 0
        missing[[m]] <- .c_get(missing,m)-used
        remaining_po[[id]] <- o$qty-used
      }
      for (rule in rules) {
        if (!isTRUE(rule$qualified)) next
        src <- rule$source
        dst <- rule$target
        factor <- .p_dec(rule$factor)
        for (id in ids) {
          o <- orders[[id]]
          if (o$material!=src || o$receipt>need_day) next
          give <- min(.c_get(missing,dst),.ec_product(remaining_po[[id]],factor))
          if (give>0) {
            take <- .p_ratio(give,1e6,factor)
            missing[[dst]] <- missing[[dst]]-give
            remaining_po[[id]] <- remaining_po[[id]]-take
            conversions[[length(conversions)+1L]] <- list(purchase_id=id,source=src,target=dst,
                                                    source_qty=.p_txt(take),target_qty=.p_txt(give))
          }
        }
      }
      for (id in ids) {
        o <- orders[[id]]
        used <- o$qty-remaining_po[[id]]
        n <- list(used=used,cancelled=0,returned=0,committed_surplus=0)
        n[[o$action]] <- o$qty-used
        pay(o$payment,.ec_product(o$qty-n$cancelled,o$due))
        pay(at,.ec_product(n$cancelled,o$fee))
        pay(o$return_day,-.ec_product(n$returned,o$credit))
        purchases[[id]] <- lapply(n,.p_txt)
      }
    }
    missing <- Filter(function(q) q>0,missing)
    .p_check(all(names(missing) %in% names(prices)),"ERR_CHANGE_UNIT_COST")
    procurement <- .p_limit(sum(vapply(names(missing),function(m) .ec_product(missing[[m]],prices[[m]]),0)))
    pay(need_day,procurement)
    if (revised) for (d in names(work$cost_by_day)) pay(d,work$cost_by_day[[d]])
    days <- sort(as.numeric(names(cash)[unlist(cash)!=0]))
    list(to_procure=.c_positive_map(missing),surplus=phy$value$surplus,reused=.c_positive_map(reused),
         installed=assets,purchase_orders=purchases,purchase_conversions=conversions,stranded_carrying_value=.p_txt(stranded_value),
         procurement_cost=.p_txt(procurement),cash_outflows=lapply(days,function(d) list(day=d,amount=.p_txt(cash[[as.character(d)]]))),
         future_cost=.p_txt(.p_limit(sum(unlist(cash)))))
  }
  baseline <- snapshot(old,FALSE)
  revised <- snapshot(new,TRUE)
  future <- revised$future_cost
  revised$future_cost <- NULL
  delta <- .p_limit(.p_dec(future,FALSE)-.p_dec(baseline$future_cost,FALSE))
  write_down <- .p_dec(.ec_default(x$noncash_write_down,0))
  diff <- .ec_empty()
  for (r in revised$cash_outflows) diff[[as.character(r$day)]] <- .p_dec(r$amount,FALSE)
  for (r in baseline$cash_outflows) {
    key <- as.character(r$day)
    diff[[key]] <- .p_limit(.c_get(diff,key)-.p_dec(r$amount,FALSE))
  }
  days <- sort(as.numeric(names(diff)[unlist(diff)!=0]))
  c(revised,list(sunk_cost=.p_txt(sunk),
     prior_purchase_payments=.p_txt(.p_limit(sum(vapply(orders,function(o) .ec_product(o$qty,o$prepaid),0)))),baseline_future_cost=baseline$future_cost,revised_future_cost=future,
                 incremental_cost=.p_txt(delta),recognized_write_down=.p_txt(write_down),economic_cost_delta=.p_txt(.p_limit(delta+write_down)),
                 delta_cash_outflows=lapply(days,function(d) list(day=d,amount=.p_txt(diff[[as.character(d)]]))),
                 baseline=baseline,work_cost=.p_txt(.p_limit(sum(unlist(work$cost_by_day)))),
                 work_schedule=work$schedule,work_finish_day=work$finish_day))
}

.ec_workflow <- function(case,old,new) {
  x <- case$execution
  if (!is.null(x$unit_costs)) .p_check(identical(x$unit_costs,case$unit_costs),"ERR_CHANGE_UNIT_COST")
  x$unit_costs <- case$unit_costs
  plan <- .wf_value(bom_change_impact(old,new,case$available,case$reuse_rules,x))
  dated <- lapply(case$milestones,function(m) {
      for(field in c("achieved_day","accepted_day"))
          if(!is.null(m[[field]]) && .p_day(m[[field]])>x$as_of) m[[field]] <- NULL
      m
  })
  dates <- .wf_value(project_change_milestones(case$jobs,case$changed_durations,dated))$milestones
  gates <- case$milestone_work
  .p_check(all(names(gates) %in% vapply(dates,"[[","","id")),"ERR_CHANGE_WORK")
  originals <- .p_named(case$milestones)
  dates <- lapply(dates,function(r) {
    needed <- unname(vapply(gates[[r$id]],.p_id,""))
    .p_check(all(needed %in% names(plan$work_schedule)),"ERR_CHANGE_WORK")
    finish <- max(r$revised_day,vapply(needed,function(k) plan$work_schedule[[k]]$finish_day,0))
    r$payment_day <- r$payment_day+finish-r$revised_day
    r$revised_day <- finish
    r$change_days <- finish-r$original_day
    facts <- originals[[r$id]]
    accepted <- .miles_achieved(facts)
    paid <- if(!is.null(facts$paid_day)) .p_day(facts$paid_day)
    if(!is.null(accepted) && accepted<=x$as_of) {
        r$revised_day <- accepted
        r$change_days <- accepted-r$original_day
        r$payment_day <- accepted+.p_day(facts$payment_lag)
    }
    if(!is.null(paid) && paid<=x$as_of) {
        .p_check(is.null(accepted) || accepted<=paid,"ERR_PAYMENT_CHRONOLOGY")
        r$payment_day <- paid
        r$settled_in_opening <- TRUE
    } else if(!is.null(facts$expected_collection_day)) {
        collect <- .p_day(facts$expected_collection_day)
        .p_check(collect>=max(x$as_of,r$revised_day),"ERR_PAYMENT_CHRONOLOGY")
        r$payment_day <- collect
    } else if(r$payment_day<x$as_of && .p_dec(r$amount)>0) {
        r$contractual_payment_day <- r$payment_day
        r["payment_day"] <- list(NULL)
    }
    r
  })
  extra <- .p_dec(case$additional_work_cost)
  d <- .p_day(case$cost_day)
  .p_check(extra==0 || d>=x$as_of,"ERR_CHANGE_DATE")
  cost <- .p_limit(.p_dec(plan$economic_cost_delta,FALSE)+extra)
  gross <- .p_limit(.p_dec(plan$revised_future_cost,FALSE)+extra)
  event <- function(id,amount) list(id=id,kind=if(amount>=0) "variable_cost" else "revenue",amount=.p_txt(abs(amount)))
  pnl <- .wf_value(economics_contribution(
    list(event("original-cost",.p_dec(plan$baseline_future_cost,FALSE))),
    list(event("revised-cost",gross),
         list(id="impairment",kind="write_down",amount=plan$recognized_write_down),
         list(id="quote",kind="revenue",amount=case$change_price)),case$currency))
  flows <- lapply(plan$cash_outflows,function(r) list(id=paste0("expense:",r$day),day=r$day,amount=.p_txt(-.p_dec(r$amount,FALSE))))
  if (extra>0) flows[[length(flows)+1L]] <- list(id="additional-work",day=d,amount=.p_txt(-extra))
  unresolved <- Filter(function(r) is.null(r$payment_day),dates)
  future <- Filter(function(r) !isTRUE(r$settled_in_opening) && !is.null(r$payment_day),dates)
  flows <- c(flows,lapply(future,function(r) list(id=paste0("milestone:",r$id),day=r$payment_day,amount=r$amount)))
  cash <- .wf_value(economics_cashflow(case$initial_cash,flows,case$currency))
  out <- c(plan,list(material_cost=plan$procurement_cost,change_cost=.p_txt(cost),contribution_delta=pnl$delta,
              milestones=dates,peak_funding=cash$peak_funding,cash_trace=cash$trace))
  if(length(unresolved)) {
      out$status <- "UNDETERMINED"
      out$code <- "ERR_COLLECTION_DATE_UNKNOWN"
      out$outstanding_milestones <- unname(lapply(unresolved,"[[","id"))
      out$cash_trace_excluding_undated <- cash$trace
      out[c("peak_funding","cash_trace")] <- list(NULL,NULL)
  }
  out
}
