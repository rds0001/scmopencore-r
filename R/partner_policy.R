# Entitled whole-unit partner inventory. Cost calculations use six-decimal fixed point.
.partner_compare <- function(x) {
  nodes <- .p_named(x$nodes); ids <- .p_sort(names(nodes))
  suppliers <- unname(vapply(x$suppliers,.p_id,""))
  .p_check(length(ids)>0 && !anyDuplicated(suppliers) && !length(intersect(suppliers,ids)))
  .p_check(setequal(names(x$demand),ids))
  demand <- lapply(x$demand,.c_vec,parse=.p_day)
  hor <- unique(lengths(demand))
  .p_check(length(hor)==1 && hor>0)
  h <- unname(hor); dates <- seq_len(h); period <- .p_day(x$periods_per_year)
  if("demand_known_day" %in% names(x)) {
    known <- x$demand_known_day
    .p_check(setequal(names(known),ids))
    missing <- list()
    for(k in ids) {
      .p_check(length(known[[k]])==h)
      for(t in dates) {
        stamp <- known[[k]][[t]]
        if(is.null(stamp) || .p_day(stamp)>0) missing[[length(missing)+1L]] <- list(node=k,day=t-1L)
      }
    }
    if(length(missing)) return(list(status="UNDETERMINED",code="ERR_COMMITMENT_NOT_VISIBLE",unconfirmed=missing))
  }
  .p_check(period>0)
  price <- .p_dec(x$unit_value); finance <- .p_ratio(price,.p_dec(x$capital_rate),1e6)
  penalty <- .p_dec(x$shortage_cost); terminal <- .p_dec(x$terminal_value)
  with_ids <- function(keys,f) stats::setNames(lapply(keys,f),keys)
  holding <- vapply(nodes,function(r) .p_dec(r$holding_cost),0.0)
  protected <- vapply(nodes,function(r) .p_day(if(is.null(r$protected)) 0 else r$protected),0L)
  flag <- function(v) {.p_check(identical(v,TRUE)||identical(v,FALSE),"ERR_TRANSFER_ENTITLEMENT");v}
  lanes <- .p_named(x$lanes)
  primary <- vapply(nodes,function(r) .p_id(r$primary_lane),"")
  .p_check(!anyDuplicated(primary) && all(primary %in% names(lanes)))
  limits <- list()
  for(k in ids) {
    key <- primary[[k]];.p_check(identical(lanes[[key]]$to,k))
    limits[[key]] <- .p_day(nodes[[k]]$max_order)
  }
  caps <- variable <- fixed <- lot <- list()
  model_lanes <- list();supplier_stock <- stats::setNames(numeric(length(suppliers)),suppliers)
  for(key in .p_sort(names(lanes))) {
    r <- lanes[[key]];a <- .p_id(r$from);b <- .p_id(r$to)
    .p_check(a %in% c(ids,suppliers) && b %in% ids && a!=b)
    lag <- .p_day(r$lead_time);step <- .p_day(if(is.null(r$lot_multiple)) 1 else r$lot_multiple)
    .p_check(lag>0 && step>0)
    eligible <- vapply(r$eligible,flag,TRUE)
    if(!is.list(r$eligible) && length(eligible)==1L) eligible <- rep(eligible,h)
    .p_check(length(eligible)==h)
    capacity <- .c_vec(r$capacity,h,scalar=!is.list(r$capacity),parse=.p_day)
    if(!is.null(limits[[key]])) capacity <- pmin(capacity,limits[[key]])
    cap <- (capacity%/%step)*step*as.numeric(eligible)
    caps[[key]] <- cap
    variable[[key]] <- .p_dec(r$unit_cost);fixed[[key]] <- .p_dec(r$fixed_cost);lot[[key]] <- step
    if(a %in% suppliers) supplier_stock[a] <- supplier_stock[a]+sum(cap)
    model_lanes[[length(model_lanes)+1L]] <- list(id=key,from=a,to=b,lead_time=lag,eligible=as.list(eligible),
      capacity=as.list(cap),unit_cost=.p_txt(variable[[key]]+finance*lag),fixed_cost=.p_txt(fixed[[key]]),dispatch_lot=step)
  }
  pending <- ids; review <- character()
  while(length(pending)) {
    layer <- pending[vapply(pending,function(k) !lanes[[primary[[k]]]]$from %in% pending,TRUE)]
    .p_check(length(layer)>0,"ERR_PRIMARY_SUPPLY_CYCLE")
    review <- c(layer,review);pending <- setdiff(pending,layer)
  }
  opening <- stats::setNames(numeric(length(ids)),ids)
  lots <- .p_named(x$inventory);moves <- .p_named(x$transit)
  .p_check(!length(intersect(names(lots),names(moves))),"ERR_DUPLICATE_ID")
  excluded <- 0; inbound <- with_ids(ids,function(k) numeric(h))
  for(r in lots) {
    k <- .p_id(r$node);q <- .p_day(r$qty);.p_check(k %in% ids)
    if(flag(r$disposal_right)) opening[k] <- opening[k]+q else excluded <- excluded+q
  }
  .p_check(all(opening[ids]>=protected[ids]),"ERR_EXISTING_PROTECTION")
  for(r in moves) {
    a <- .p_id(r$from);b <- .p_id(r$to);t <- .p_day(r$arrival_day);q <- .p_day(r$qty)
    .p_check(a %in% c(suppliers,ids) && b %in% ids && a!=b && t<h)
    if(flag(r$disposal_right)) inbound[[b]][t+1L] <- inbound[[b]][t+1L]+q else excluded <- excluded+q
  }
  parameters <- with_ids(ids,function(k) {
    r <- nodes[[k]];key <- primary[[k]];lane <- lanes[[key]]
    if(!is.null(r$protection_periods))
      .p_check(.p_day(r$protection_periods)==lane$lead_time,"ERR_PROTECTION_HORIZON")
    for(pt in r$protection_distribution) .p_day(pt$qty)
    protection <- .wf_value(inventory_safety_stock(protection_distribution=r$protection_distribution,
                                                   service_probability=r$service_probability))
    q <- .wf_value(inventory_feasible_lot(r$annual_demand,.p_txt(fixed[[key]]),
      .p_txt(period*(holding[[k]]+finance)),lot[[key]],lot[[key]],r$max_order))
    list(lot_qty=as.numeric(q$qty),reorder_point=as.numeric(protection$reorder_point),safety_stock=protection$safety_stock)
  })

  replay <- function(optimized=NULL) {
    stock <- opening;arrivals <- inbound
    trips <- trace <- list();lost <- good <- onhand <- transit <- peak <- 0
    purchase <- transfer <- storage <- 0
    for(t in dates) {
      begin <- stock
      received <- vapply(arrivals,"[[",0.0,t)
      dispatched <- served <- stats::setNames(numeric(length(ids)),ids)
      for(k in ids) {
        stock[k] <- stock[k]+received[[k]]
        served[k] <- if(!is.null(optimized)) demand[[k]][t]-optimized$unmet[[k]][[t]]
                     else min(demand[[k]][t],stock[[k]]-protected[[k]])
        stock[k] <- stock[k]-served[k]
        .p_check(served[k]>=0 && served[k]<=demand[[k]][t] && stock[k]>=protected[[k]],"ERR_SOLUTION_CHECK")
      }
      move <- function(key,n) {
        r <- lanes[[key]];a <- r$from;b <- r$to;arrival <- t+as.double(r$lead_time)
        .p_check(n>0 && n<=caps[[key]][t] && n%%lot[[key]]==0 && arrival<=h,"ERR_SOLUTION_CHECK")
        cost <- .p_limit(variable[[key]]*n+fixed[[key]])
        if(a %in% ids) {
          .p_check(stock[[a]]-protected[[a]]>=n,"ERR_SOLUTION_CHECK")
          stock[a] <<- stock[a]-n;dispatched[a] <<- dispatched[a]+n;transfer <<- transfer+cost
        } else purchase <<- purchase+cost
        arrivals[[b]][arrival] <<- arrivals[[b]][arrival]+n
        trips[[length(trips)+1L]] <<- list(lane=key,ship_day=t-1L,arrival_day=arrival-1L,qty=n)
      }
      future <- dates[dates>t]
      if(is.null(optimized)) {
        for(k in review) {
          key <- primary[[k]];r <- lanes[[key]];a <- r$from;q <- parameters[[k]]$lot_qty
          if(t+as.double(r$lead_time)>h) next
          position <- stock[[k]]-protected[[k]]+sum(arrivals[[k]][future]);s <- parameters[[k]]$reorder_point
          available <- if(a %in% ids) min(caps[[key]][t],stock[[a]]-protected[[a]]) else caps[[key]][t]
          if(position<=s) {
            n <- min(1+(s-position)%/%q,available%/%q)*q
            if(n>0) move(key,n)
          }
        }
      } else for(r in optimized$transfers) if(r$ship_day==t-1L) move(r$lane,r$sent)
      units <- sum(stock);pipe <- sum(vapply(arrivals,function(v) sum(v[future]),0.0))
      capital <- .p_limit(price*(units+pipe))
      good <- good+sum(served);lost <- lost+sum(vapply(demand,"[[",0.0,t))-sum(served)
      onhand <- onhand+units;transit <- transit+pipe;peak <- max(peak,capital)
      storage <- .p_limit(storage+sum(holding[ids]*stock[ids]))
      by_node <- with_ids(ids,function(k) list(opening=begin[[k]],arrivals=received[[k]],departures=dispatched[[k]],
                         served=served[[k]],unmet=demand[[k]][t]-served[[k]],ending=stock[[k]]))
      trace[[t]] <- list(day=t-1L,nodes=by_node,owned_transit=pipe,capital=.p_txt(capital))
    }
    capital <- .p_limit(price*(onhand+transit));interest <- .p_limit(finance*(onhand+transit))
    credit <- .p_limit(terminal*sum(stock));cost <- .p_limit(purchase+transfer+storage+interest+penalty*lost-credit)
    if(!is.null(optimized)) {
      initial_carry <- finance*sum(vapply(inbound,function(arr) sum((dates-1L)*arr),0.0))
      .p_check(cost==.p_dec(optimized$total_cost,FALSE)+initial_carry,"ERR_SOLUTION_CHECK")
    }
    list(served=good,unmet=lost,fill_rate=if(good+lost>0) good/(good+lost),transfers=trips,trace=trace,
      terminal_stock=as.list(stock),on_hand_unit_periods=onhand,transit_unit_periods=transit,
      capital_periods=.p_txt(capital),average_capital=capital/1e6/h,peak_capital=.p_txt(peak),
      purchase_cost=.p_txt(purchase),transfer_cost=.p_txt(transfer),storage_cost=.p_txt(storage),
      finance_cost=.p_txt(interest),shortage_cost=.p_txt(lost*penalty),terminal_credit=.p_txt(credit),total_cost=.p_txt(cost))
  }
  all_demand <- c(demand,with_ids(suppliers,function(k) numeric(h)))
  optimized <- .wf_value(multiechelon_rebalance(as.list(c(opening,supplier_stock)),all_demand,
    as.list(c(protected,stats::setNames(numeric(length(suppliers)),suppliers))),model_lanes,.p_txt(penalty),
    dated=list(receipts=inbound,holding_cost=with_ids(ids,function(k) .p_txt(holding[[k]]+finance)),
               terminal_value=with_ids(ids,function(k) .p_txt(terminal)))))
  local <- replay();coordinated <- replay(optimized)
  saving <- .p_dec(local$total_cost,FALSE)-.p_dec(coordinated$total_cost,FALSE)
  .p_check(saving>=0,"ERR_SOLUTION_CHECK")
  list(local_parameters=parameters,local=local,coordinated=coordinated,savings=.p_txt(saving),
       served_gain=coordinated$served-local$served,excluded_units=excluded,
       capital_periods_change=.p_txt(.p_dec(coordinated$capital_periods)-.p_dec(local$capital_periods)))
}
