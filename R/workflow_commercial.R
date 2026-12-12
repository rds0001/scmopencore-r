# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

compare_customer_solutions <- function(inputs) {
  .wf("W12",function() {
    x <- inputs
    rows <- .p_named(x$alternatives)
    points <- candidates <- list()
    for (id in .p_sort(names(rows))) {
      option <- rows[[id]]
      point <- list(status="INELIGIBLE",finish_day=NULL,tco=NULL,kg_co2e=NULL)
      if (isTRUE(option$qualified) && identical(option$functional_unit,x$functional_unit)) {
        plan <- do.call(promise_ctp,option$ctp)
        point$status <- plan$status
        if (plan$status %in% c("ERROR","UNAVAILABLE","NOT_SOLVED","NOT_CONVERGED"))
          .wf_value(plan)
        point["finish_day"] <- list(plan$value$finish_day)
        if (plan$status=="OK") {
          costs <- .wf_value(economics_lifecycle_tco(list(option),x$functional_unit,x$discount_rate,
                                                      x$horizon_years,x$currency,x$price_basis),c("OK","UNDETERMINED"))
          if (is.null(costs$present_cost[[id]])) point$status <- "INELIGIBLE"
          else {
            point$tco <- costs$present_cost[[id]]
            foot <- do.call(emissions_product_footprint,option$footprint)
            point$status <- foot$status
            if (foot$status=="OK") {
              basis <- option$footprint$profile$functional_unit
              if (!is.null(basis) && !identical(basis,x$functional_unit)) point$status <- "FOOTPRINT_UNIT_MISMATCH"
              else point$kg_co2e <- foot$value$per_unit
            }
          }
        }
      }
      cash <- NULL
      if (point$status!="INELIGIBLE" && "payments" %in% names(option) && !is.null(x$initial_cash))
        cash <- .wf_value(economics_cashflow(x$initial_cash,option$payments,x$currency,option$milestones))
      point["cash"] <- list(cash)
      if (point$status=="OK" && !is.null(x$funding_limit)) {
        limit <- .q_nonnegative(x$funding_limit)
        if (is.null(cash) || length(cash$deferred)) point$status <- "UNDETERMINED"
        else if (.q_cmp(.q(cash$peak_funding),limit)>0) point$status <- "FUNDING_LIMIT"
      }
      if (point$status=="OK")
        candidates[[length(candidates)+1L]] <- list(id=id,feasible=TRUE,objectives=point[c("finish_day","tco","kg_co2e")])
      points[[id]] <- point
    }
    front <- .wf_value(scenarios_pareto(candidates,list(finish_day="min",tco="min",kg_co2e="min")))$front
    peers <- Filter(function(row) isTRUE(row$qualified) && identical(row$functional_unit,x$functional_unit),rows)
    benchmarks <- list()
    for (field in c("purchase_price","standalone_ready_day")) {
      present <- vapply(peers,function(row) !is.null(row[[field]]),TRUE)
      missing <- .p_sort(names(peers)[!present])
      leaders <- character()
      if (length(peers) && !length(missing)) {
        claims <- vapply(peers,function(row) {
          if (field=="purchase_price") .p_dec(row[[field]]) else .p_day(row[[field]])
        },0)
        leaders <- .p_sort(names(claims)[claims==min(claims)])
      }
      benchmarks[[field]] <- list(leaders=as.list(leaders),missing=as.list(missing))
    }
    list(status=if (length(front)) "OK" else "UNDETERMINED", points=points,front=front,benchmarks=benchmarks)
  })
}

reconcile_project_invoice <- function(inputs) {
  .wf("W13",function() {
    x <- inputs
    if ("procure_to_pay" %in% names(x)) {
      .p_check(all(names(x) %in% c("procure_to_pay","procurement_evidence")),"ERR_PROCUREMENT_PROFILE")
      w <- x$procure_to_pay
      if ("procurement_evidence" %in% names(x)) w <- .p2p_attach(w,x$procurement_evidence)
      return(.p2p_run(w))
    }
    cut <- .p_day(x$invoice_day)
    if ("known_at" %in% names(x)) cut <- min(cut,.p_day(x$known_at))
    if ("commercial_review" %in% names(x))
      cut <- min(cut,.p_day(x$commercial_review$negotiation$known_at))
    for (term in x$indexation$indices) {
      if (.q_nonnegative(term$weight)[1]>0 && "known_at" %in% names(term) && .p_day(term$known_at)>cut)
        return(list(status="UNDETERMINED",code="INDEX_NOT_YET_KNOWN"))
    }
    indexed <- .wf_value(do.call(procurement_indexed_price,x$indexation))
    terms <- x$match
    terms$contract_unit_price <- indexed$landed_price
    match <- do.call(procurement_match_documents,terms)
    .wf_value(match,c("APPROVE","REVIEW"))
    flows <- x$other_payments
    .p_check(!"project_invoice" %in% vapply(flows,function(p) p$id,""),"ERR_INVOICE_PAYMENT_ID")
    posted <- "0"
    credit <- !is.null(terms$credit_against)
    paid <- .p_day(x$invoice_day)
    if (credit && !is.null(x$credit_refund_day)) {
      .p_check(.p_day(x$credit_refund_day)>=paid)
      paid <- x$credit_refund_day
    }
    if (match$status=="APPROVE" && (!credit || !is.null(x$credit_refund_day))) {
      posted <- match$value$invoice_amount
      flows[[length(flows)+1L]] <- list(id="project_invoice",day=paid,amount=.p_txt(-.p_dec(posted,FALSE)),milestone=x$invoice_milestone)
    }
    cash <- .wf_value(economics_cashflow(x$initial_cash,flows,x$currency,x$milestones))
    if ("project_invoice" %in% unlist(cash$deferred)) posted <- "0"
    result <- list(indexed_unit_price=indexed$landed_price,invoice_status=match$status,claim_amount=if(is.null(match$value$claim_amount)) "0" else match$value$claim_amount,
         cash_posted=posted,peak_funding=cash$peak_funding,closing_cash=cash$closing)
    if (credit && match$status=="APPROVE") {
      result$cumulative_invoiced_qty <- match$value$cumulative_invoiced_qty
      result$remaining_creditable_amount <- match$value$remaining_creditable_amount
    }
    if (credit) result$credit_recognized <- if(match$status=="APPROVE") .p_txt(-.p_dec(match$value$invoice_amount,FALSE)) else "0"
    if ("commercial_review" %in% names(x))
      result$commercial_review <- .invoice_comparison(x,indexed$landed_price,match,cash)
    result
  })
}

.invoice_comparison <- function(x,contract_price,matched,cash) {
  review <- x$commercial_review
  line <- x$match
  .p_check(is.null(line$credit_against),"ERR_NEGOTIATION_CREDIT")
  qty <- .q_nonnegative(line$invoice_qty)
  .p_check(qty[1]>0,"ERR_NEGOTIATION_QUANTITY")
  costing <- do.call(procurement_should_cost,c(review$should_cost,list(quoted_unit_price=line$invoice_unit_price)))
  .wf_value(costing,c("OK","UNDETERMINED"))
  policy <- review$negotiation
  .p_check(!"offer" %in% names(policy),"ERR_NEGOTIATION_PRICE")
  naive_terms <- line
  naive_terms$previously_invoiced_qty <- 0
  naive <- do.call(procurement_match_documents,c(naive_terms,list(contract_unit_price=contract_price)))
  result <- list(should_cost=costing$value,should_cost_status=costing$status,cumulative_match=matched$value$code,
                 standalone_match=naive$value$code,scheduled_cash=cash)
  billed <- .q_plus(qty,.q_nonnegative(line$previously_invoiced_qty))
  if (.q_cmp(billed,.q_nonnegative(line$received_qty))>0) {
    result$negotiation <- list(action="NO_ACTION",reason="receipt_balance",proposal=NULL,next_round=.p_day(policy$round_number))
    result$comparison_status <- "INSUFFICIENT_UNBILLED_RECEIPTS"
    return(result)
  }
  decision <- .wf_value(do.call(procurement_negotiate,c(policy,list(offer=line$invoice_unit_price))))
  result$negotiation <- decision
  if (!decision$action %in% c("ACCEPT","COUNTER")) {
    result$comparison_status <- decision$action
    return(result)
  }
  paid <- .p_day(review$proposal_day)
  .p_check(paid>=.p_day(policy$known_at),"ERR_PROPOSAL_DATE")
  .p_check("project_events" %in% names(review))
  option <- function(price,payment_day,milestone) {
    amount <- .q_mul(qty,.q_nonnegative(price))
    cost <- list(id="project_invoice",kind="variable_cost",amount=.q_text(amount))
    transfer <- list(id="project_invoice",day=payment_day,milestone=milestone,amount=.q_text(.q_plus(.q(0),amount,-1)))
    list(events=c(review$project_events,list(cost)),cash=.wf_value(economics_cashflow(x$initial_cash,c(x$other_payments,list(transfer)),x$currency,x$milestones)))
  }
  base <- option(contract_price,.p_day(x$invoice_day),x$invoice_milestone)
  proposal <- option(decision$proposal,paid,review$proposal_milestone)
  c(result,list(comparison_status="CONDITIONAL",contract_cash=base$cash,proposal_cash=proposal$cash,
        contribution=.wf_value(economics_contribution(base$events,proposal$events,x$currency))))
}

plan_replenishment <- function(inputs) {
  .wf("W14",function() {
    .p_check(is.list(inputs))
    if (identical(inputs$profile,"holdout")) return(.w14_holdout(inputs))
    x <- inputs
    n <- .p_day(x$forecast_horizon)
    window <- if(is.null(x$window)) 1L else x$window
    season <- if(is.null(x$seasonal_period)) 1L else x$seasonal_period
    score <- .wf_value(demand_backtest(x$series,x$origins,x$horizons,x$method,window,season))
    forecast <- .wf_value(demand_forecast_baseline(x$series,n,x$method,window,season))$forecast
    days <- vapply(x$planning_periods,.p_id,"")
    .p_check(length(days)==n && !anyDuplicated(days))
    .p_check(all(vapply(x$firm_orders,function(r) r$period %in% days,TRUE)))
    combined <- .wf_value(demand_consume_forecast(stats::setNames(forecast,days),x$firm_orders))
    qty <- lapply(days,function(d) combined$periods[[d]]$total)
    plan <- .wf_value(planning_mrp(qty,x$scheduled_receipts,x$initial_stock,x$lead_time,x$minimum_lot,x$lot_multiple))
    c(list(forecast=forecast,backtest_metrics=score$metrics,combined_demand=qty),plan[c("planned_receipts","planned_releases","past_due")])
  })
}

# Commit each selected minimum to a dedicated sink on the same physical lane.
.wf_network_cost <- function(sites,demand,lanes,deadlines) {
  usable <- Filter(function(lane) {
    .p_check(lane$customer %in% names(demand))
    due <- deadlines[[lane$customer]]
    (is.null(due) || .p_day(lane$lead_time)<=.p_day(due)) &&
      (!"eligible" %in% names(lane) || isTRUE(lane$eligible))
  }, lanes)
  rows <- .p_named(usable)
  minima <- vapply(rows,function(lane) .p_day(.mb_value(lane$minimum_qty,0)),0L)
  choices <- .p_sort(names(minima)[minima>0])
  .p_check(length(choices)<=16L,"ERR_ENUMERATION_LIMIT")
  best <- NULL
  for (mask in seq.int(0,2^length(choices)-1)) {
    selected <- choices[as.logical(intToBits(mask)[seq_along(choices)])]
    targets <- demand
    arcs <- list()
    for (key in names(rows)) {
      lane <- rows[[key]]
      minimum <- minima[[key]]
      if (minimum>0 && (!key %in% selected || minimum>lane$capacity)) next
      lane$capacity <- lane$capacity-minimum
      arcs[[length(arcs)+1L]] <- lane
      if (minimum>0) {
        customer <- lane$customer
        sink <- paste0("reserved:",key)
        .p_check(!sink %in% c(names(demand),names(rows)),"ERR_DUPLICATE_ID")
        targets[[customer]] <- max(0,targets[[customer]]-minimum)
        targets[[sink]] <- minimum
        lane$id <- lane$customer <- sink
        lane$capacity <- minimum
        arcs[[length(arcs)+1L]] <- lane
      }
    }
    fit <- network_facility_location(sites,targets,arcs)
    if (fit$status=="INFEASIBLE") next
    solved <- .wf_value(fit)
    cost <- solved$total_cost
    keys <- .p_sort(names(rows))
    amounts <- stats::setNames(lapply(keys,function(key)
        .c_get(solved$flow,key) + if (key %in% selected) minima[[key]] else 0),keys)
    delta <- if (is.null(best)) -1 else .q_cmp(.q(cost),.q(best$cost))
    if (delta<0 || (delta==0 && length(keys) &&
        .p_score_wins(-unlist(amounts),-unlist(best$shipments))))
      best <- list(cost=cost,shipments=amounts)
  }
  best
}

compare_supply_networks <- function(inputs) {
  .wf("W15",function() {
    x <- inputs
    if ("dispatch" %in% names(x)) {
      .p_check(all(names(x) %in% c("dispatch","compare_rules")) &&
               (!"compare_rules" %in% names(x) || identical(x$compare_rules,TRUE) || identical(x$compare_rules,FALSE)),
               "ERR_NETWORK_PROFILE")
      plan <- .ds_dispatch(x$dispatch)
      if (isTRUE(x$compare_rules)) {
        rules <- c("cheapest_lane","nearest_warehouse")
        plan$baselines <- stats::setNames(lapply(rules,function(rule) {
          outcome <- .ds_dispatch(x$dispatch,rule)
          if (is.null(outcome$status)) outcome$status <- "OK"
          outcome
        }),rules)
      }
      return(plan)
    }
    models <- .p_named(x$networks)
    probs <- .p_map(x$probabilities,.q_nonnegative)
    .p_check(.q_cmp(Reduce(.q_plus,probs,init=.q(0)),.q(1))==0,"ERR_PROBABILITIES")
    results <- list()
    best <- NULL
    bestscore <- NULL
    for (id in .p_sort(names(models))) {
      net <- models[[id]]
      .p_check(setequal(names(net$scenario_demand),names(probs)))
      locations <- .p_named(net$sites)
      dependencies <- lapply(locations,function(site) vapply(site$dependency_groups,.p_id,""))
      .p_check(all(names(net$scenario_outages) %in% names(probs)) &&
               all(unlist(net$scenario_outages) %in% unlist(dependencies)),"ERR_NETWORK_OUTAGE")
      budget <- if (!is.null(net$max_fixed_cost)) .p_dec(net$max_fixed_cost)
      tail_limit <- if (!is.null(net$max_cvar)) .q_nonnegative(net$max_cvar)
      optional <- .p_sort(names(Filter(function(s) !isTRUE(s$mandatory_open),locations)))
      mandatory <- setdiff(names(locations),optional)
      modules <- list()
      for (site in .p_sort(names(locations))) {
        parts <- .p_named(.mb_value(locations[[site]]$capacity_modules,list()))
        for (key in .p_sort(names(parts))) {
          part <- parts[[key]]
          stage <- .mb_value(part$decision_stage,"recourse")
          .p_check(stage %in% c("opening","recourse"))
          if (stage=="opening") {
            modules[[length(modules)+1L]] <- list(site=site,id=key,
                capacity=.p_day(part$capacity),cost=.p_dec(part$cost))
            parts[[key]] <- NULL
          }
        }
        locations[[site]]$capacity_modules <- unname(parts)
      }
      n <- length(optional)+length(modules)
      .p_check(n<=16L)
      chosen <- list(status="INFEASIBLE",open_sites=NULL,expected_cost=NULL,cvar=NULL)
      optimal <- NULL
      for (mask in seq.int(0,2^n-1)) {
        bits <- as.logical(intToBits(mask))
        active <- .p_sort(c(mandatory,optional[bits[seq_along(optional)]]))
        bought <- modules[bits[length(optional)+seq_along(modules)]]
        if (any(vapply(bought,function(part) !part$site %in% active,FALSE))) next
        forced <- lapply(locations[active],function(s) {s$mandatory_open<-TRUE; s})
        for (part in bought) {
          site <- part$site
          forced[[site]]$capacity <- forced[[site]]$capacity+part$capacity
          forced[[site]]$fixed_cost <- .p_txt(.p_limit(.p_dec(forced[[site]]$fixed_cost)+part$cost))
        }
        if (!is.null(budget) && sum(vapply(forced,function(site) .p_dec(site$fixed_cost),0))>budget) next
        scenario_costs <- scenario_shipments <- list()
        ev <- .q(0)
        losses <- list()
        feasible <- TRUE
        for (state in names(probs)) {
          outage <- unlist(net$scenario_outages[[state]])
          available <- Filter(function(k) !length(intersect(dependencies[[k]],outage)),active)
          links <- Filter(function(l) l$site %in% available,net$lanes)
          amount <- .wf_network_cost(unname(forced),net$scenario_demand[[state]],links,net$max_lead_time)
          if (is.null(amount)) { feasible <- FALSE; break }
          ids <- names(.p_named(net$lanes))
          scenario_shipments[[state]] <- stats::setNames(lapply(ids,function(key)
            .c_get(amount$shipments,key)),ids)
          amount <- amount$cost
          scenario_costs[[state]] <- amount
          ev <- .q_plus(ev,.q_mul(probs[[state]],.q(amount)))
          losses[[length(losses)+1L]] <- list(loss=amount,prob=.q_text(probs[[state]]))
        }
        if (!feasible) next
        tail <- .wf_value(scenarios_cvar(x$alpha,losses))$cvar
        if (!is.null(tail_limit) && .q_cmp(.q(tail),tail_limit)>0) next
        score <- -c(.q_value(ev),.scm_num(tail))
        if (is.null(optimal) || .p_score_wins(score,optimal) ||
            (identical(score,optimal) && .p_path_before(active,unlist(chosen$open_sites,use.names=FALSE)))) {
          optimal <- score
          chosen <- list(status="OK",open_sites=as.list(active),expected_cost=.q_text(ev),cvar=tail)
          chosen$scenario_shipments <- scenario_shipments
          if (length(modules)) chosen$opening_modules <- lapply(bought,function(part) part[c("site","id")])
          if (length(modules) || length(net$scenario_outages) || !is.null(budget) || !is.null(tail_limit))
            chosen$scenario_costs <- scenario_costs
        }
      }
      results[[id]] <- chosen
      if (!is.null(optimal) && .p_score_wins(optimal,bestscore)) { best <- id; bestscore <- optimal }
    }
    list(status=if(is.null(best)) "INFEASIBLE" else "OK", best=best,options=results)
  })
}

select_trade_route <- function(inputs) {
  .wf("W16",function() {
    x <- inputs
    rows <- .p_named(x$routes)
    out <- list()
    best <- NULL
    bestcost <- Inf
    for (id in .p_sort(names(rows))) {
      r <- rows[[id]]
      checks <- list(rules=do.call(trade_evaluate_rules,r$rules))
      methods <- list(origin_check=trade_origin, diligence_check=trade_due_diligence,
                      product_check=trade_product_restrictions, customs_check=trade_customs_cost,
                      cbam_check=trade_cbam)
      for (key in intersect(names(methods), names(r))) {
        checks[[key]] <- do.call(methods[[key]], r[[key]])
      }
      flags <- vapply(checks, function(check) check$status, "")
      charges <- r$charges
      for (key in c("customs_check","cbam_check")) {
        if (!identical(checks[[key]]$status,"OK")) next
        carbon <- key=="cbam_check"
        price <- checks[[key]]$value[[if (carbon) "cash_cost" else "duty"]]
        fx <- if (carbon && x$currency!="EUR") r$eur_to_currency else "1"
        if (!carbon) {
          price <- .mb_value(checks[[key]]$value$settlement$economic_cost,price)
          if (.mb_value(r$customs_check$transaction$currency,x$currency)!=x$currency) fx <- r$customs_fx_to_currency
        }
        if (is.null(price) || is.null(fx)) {
          flags <- c(flags,"UNDETERMINED")
          next
        }
        charges[[length(charges)+1L]] <- list(id=if (carbon) "route_cbam" else "route_duty",
            amount=price,fx_to_currency=fx,buyer_pays=TRUE,included_in_price=FALSE,recoverable=FALSE)
      }
      status <- if ("ERROR" %in% flags) "ERROR" else if (any(flags %in% c("FAIL","BLOCK"))) "BLOCK" else
        if (all(flags %in% c("PASS","OK","NOT_APPLICABLE"))) "PASS" else "UNDETERMINED"
      cost <- NULL
      if (status=="PASS") {
        cost <- .wf_value(economics_landed_cost(r$qty,r$unit_price,charges,x$currency))$landed_cost
        if (.scm_num(cost)<bestcost) { best <- id; bestcost <- .scm_num(cost) }
      }
      out[[id]] <- list(status=status,landed_cost=cost)
      if (length(checks)>1L) out[[id]]$checks <- lapply(checks,function(check)
        list(status=check$status,value=check$value))
    }
    list(status=if(!is.null(best)) "OK" else if(any(vapply(out,function(r) r$status=="UNDETERMINED",TRUE))) "UNDETERMINED" else "BLOCK",
         best=best,options=out)
  })
}

value_information <- function(inputs) {
  .wf("W17",function() {
    x <- inputs
    costs <- .wf_value(scenarios_evaluate(x$plans,x$probabilities,names(x$plans)[1L]))
    signal <- .wf_value(scenarios_information_value(x$plans,x$probabilities,x$likelihoods,
        commitment_day=x$commitment_day,signal_day=x$signal_day))
    exact <- stats::setNames(lapply(names(x$probabilities),function(id) stats::setNames(list(1),id)),names(x$probabilities))
    perfect <- .wf_value(scenarios_information_value(x$plans,x$probabilities,exact))
    fee <- .p_limit(.p_dec(x$information_cost)+.p_dec(x$delay_cost))
    net <- .p_limit(.p_dec(signal$gross_value)-fee)
    payment <- if (net>0) list(list(id="information",day=0L,amount=.p_txt(-fee))) else list()
    list(recommendation=if(net>0) "BUY" else "DECLINE",evsi=signal$gross_value,evpi=perfect$gross_value,
         net_value=.p_txt(net),without_signal_action=costs$lowest_expected_cost,signal_policy=signal$policy,
         peak_funding=.wf_cash(x,payment)$peak_funding)
  })
}

plan_recall <- function(inputs) {
  .wf("W18",function() {
    if ("restoration" %in% names(inputs)) return(.rec_restoration(inputs))
    x <- inputs
    traced <- .wf_value(service_trace_recall(x$events,x$affected,x$as_of,x$known_at))
    lots <- vapply(traced$lots,.rec_ref,"")
    direct <- vapply(traced$assets,.rec_ref,"")
    roster <- .p_sort(union(names(x$asset_lots),names(x$asset_jobs)))
    refs <- vapply(roster,function(a) {
      ref <- x$asset_identities[[a]]; .rec_ref(if(is.null(ref)) a else ref)
    },"")
    .p_check(!anyDuplicated(refs),"ERR_RECALL_IDENTITY")
    selected <- roster[refs %in% direct | vapply(roster,function(a) {
      lot <- x$asset_lots[[a]]; !is.null(lot) && .rec_ref(lot) %in% lots
    },TRUE)]
    unlisted <- unname(traced$assets[!direct %in% refs])
    assets <- c(as.list(selected),unlisted)
    items <- Filter(function(r) {
      ref <- x$item_identities[[r$id]]; .rec_ref(if(is.null(ref)) r$id else ref) %in% lots
    },x$items)
    names <- vapply(items,"[[","","id")
    options <- Filter(function(r) r$item %in% names,x$options)
    returns <- .wf_value(service_return_disposition(items,options))
    missing <- length(unlisted)>0 || any(!selected %in% names(x$asset_jobs))
    tasks <- unname(x$asset_jobs[intersect(selected,names(x$asset_jobs))])
    dispatch <- service_dispatch(tasks,x$teams,x$travel_time,x$distance)
    status <- dispatch$status
    if(status=="OK" && (missing || length(traced$coverage_gaps))) status <- "UNDETERMINED"
    plan <- dispatch$value
    list(status=status,affected_assets=assets,coverage_gaps=traced$coverage_gaps,
         dispositions=returns$items,routes=if(is.null(plan$routes)) .rec_map() else plan$routes,
         finish_days=if(is.null(plan$finish_days)) .rec_map() else plan$finish_days)
  })
}
