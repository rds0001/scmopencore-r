# Dated restoration, technical release, contractual claims and perishable final buys.
.service_circulation <- function(failures,initial,capacity,repair_days,cycle) {
  path <- .c_vec(failures,parse=.p_day)
  n <- length(path)
  .p_check(n>0 && is.list(cycle))
  cap <- .c_vec(capacity,n,TRUE,.p_day)
  receipts <- .c_vec(if(is.null(cycle$new_receipts)) 0 else cycle$new_receipts,n,TRUE,.p_day)
  lead <- .p_day(repair_days)
  delivery <- .p_day(cycle$delivery_days)
  collect <- .p_day(cycle$core_transport_days)
  outbound <- .p_day(cycle$return_transport_days)
  sla <- .p_day(cycle$sla_days)
  yield <- .p_dec(cycle$repair_yield)
  .p_check(lead>0 && yield<=1e6)
  good <- .p_day(initial)
  transport <- vector("list",n)
  arrive <- complete <- release <- waiting <- on_time <- late <- numeric(n)
  transit <- to_shop <- queue <- wip <- inbound <- scrap <- total_completed <- new_total <- 0
  backlog <- 0
  first <- 1L
  trace <- cohorts <- vector("list",n)
  for(i in seq_len(n)) {
    finish <- complete[i]
    passed <- floor(.p_limit((total_completed+finish)*yield)/1e6)-floor(.p_limit(total_completed*yield)/1e6)
    total_completed <- total_completed+finish
    wip <- wip-finish
    scrap <- scrap+finish-passed
    inbound <- inbound+passed
    if(i+as.double(outbound)<=n) release[i+outbound] <- release[i+outbound]+passed
    good <- good+receipts[i]+release[i]
    new_total <- new_total+receipts[i]
    inbound <- inbound-release[i]
    waiting[i] <- path[i]
    dispatched <- 0
    while(first<=i && good>0) {
      take <- min(good,waiting[first])
      if(take>0) {
        if(i+as.double(delivery)<=n) {
          dest <- i+delivery
          transport[[dest]] <- c(transport[[dest]],list(c(first,take)))
        }
        good <- good-take
        waiting[first] <- waiting[first]-take
        dispatched <- dispatched+take
      }
      if(waiting[first]==0) first <- first+1L
    }
    transit <- transit+dispatched
    served <- immediate <- 0
    for(event in transport[[i]]) {
      origin <- event[1]; qty <- event[2]
      served <- served+qty
      if(origin==i) immediate <- immediate+qty
      if(i-origin<=sla) on_time[origin] <- on_time[origin]+qty else late[origin] <- late[origin]+qty
    }
    transit <- transit-served
    to_shop <- to_shop+served
    if(i+as.double(collect)<=n) arrive[i+collect] <- arrive[i+collect]+served
    to_shop <- to_shop-arrive[i]
    queue <- queue+arrive[i]
    launched <- min(cap[i],queue)
    queue <- queue-launched
    wip <- wip+launched
    if(i+as.double(lead)<=n) complete[i+lead] <- complete[i+lead]+launched
    backlog <- backlog+path[i]-served
    .p_check(good+transit+to_shop+queue+wip+inbound+scrap==initial+new_total,"ERR_SPARES_BALANCE")
    trace[[i]] <- list(day=i-1L,failures=path[i],dispatched=dispatched,served=served,immediate=immediate,backlog=backlog,
      serviceable=good,in_delivery=transit,cores_in_transit=to_shop,awaiting_repair=queue,in_repair=wip,
      completed=finish,passed=passed,return_in_transit=inbound,released=release[i],started=launched,
      new_receipts=receipts[i],scrapped=scrap)
  }
  pending <- path-on_time-late
  overdue <- pending*(as.double(seq_len(n))+sla<=n)
  for(i in seq_len(n)) cohorts[[i]] <- list(failure_day=i-1L,failures=path[i],restored_on_time=on_time[i],
    restored_late=late[i],pending_overdue=overdue[i],pending_within_sla=pending[i]-overdue[i])
  .p_check(sum(on_time+late)+backlog==sum(path),"ERR_SPARES_BALANCE")
  list(trace=trace,cohorts=cohorts,ending_backlog=backlog,ending_serviceable=good,scrapped=scrap,
       restored_on_time=sum(on_time),restored_late=sum(late),pending_overdue=sum(overdue),pending_within_sla=sum(pending-overdue))
}

.service_warranty <- function(w,qty,at) {
  make <- function(s,q,t) list(warranty_status=s,refund_amount=q,payment_day=t)
  if(is.null(w)) return(make("NONE","0",NULL))
  start <- .p_day(w$valid_from); end <- .p_day(w$valid_until)
  claim <- .p_day(w$claim_day); lag <- .p_day(w$payment_lag)
  rate <- .p_dec(w$unit_refund)
  .p_check(start<end && (is.null(w$covered) || identical(w$covered,TRUE) || identical(w$covered,FALSE)))
  if(claim>at) return(make("PENDING",NULL,NULL))
  if(claim>=end) return(make("EXPIRED","0",NULL))
  if(claim<start || identical(w$covered,FALSE)) return(make("DENIED","0",NULL))
  if(is.null(w$covered)) return(make("REVIEW",NULL,NULL))
  make("COVERED",.p_txt(.p_ratio(qty,rate,1e6)),as.double(claim)+lag)
}

.service_assess <- function(items,options,as_of) {
  at <- .p_day(as_of)
  lots <- .p_named(items); routes <- .p_named(options)
  serials <- character()
  for(r in routes) .p_check(r$item %in% names(lots))
  results <- stats::setNames(list(),character())
  for(k in names(lots)) {
    item <- lots[[k]]
    qty <- .p_dec(item$qty)
    .p_check(qty>0)
    if("serial_id" %in% names(item)) {
      serial <- .p_id(item$serial_id)
      .p_check(!serial %in% serials && qty==1e6,"ERR_RETURN_SERIAL")
      serials <- c(serials,serial)
    }
    meta <- c(.service_warranty(item$warranty,qty,at),
              list(available_qty="0",unreleased_qty=.p_txt(qty),planned_output_day=NULL))
    gates <- list(item$hazardous,item$blocked)
    .p_check(all(vapply(gates,function(v) is.null(v)||identical(v,TRUE)||identical(v,FALSE),FALSE)))
    if(any(vapply(gates,isTRUE,FALSE)))
      result <- list(status="BLOCK",reason=if(isTRUE(item$hazardous)) "hazardous" else "blocked")
    else if(any(vapply(gates,is.null,FALSE))) result <- list(status="REVIEW",reason="missing_safety_evidence")
    else {
      plans <- Filter(function(r) r$item==k,routes)
      e <- item$release
      if(!is.null(e)) {
        release_day <- .p_day(e$day)
        if(release_day<=at) {
          id <- .p_id(e$option_id)
          .p_check(id %in% names(plans))
          plans <- plans[id]
        }
      }
      selected <- service_return_disposition(list(item),unname(plans))
      .p_check(selected$status=="OK")
      result <- selected$value$items[[k]]
      if(result$status=="OK") {
        choice <- routes[[result$option]]
        if("turnaround_days" %in% names(choice)) meta$planned_output_day <- as.double(at)+.p_day(choice$turnaround_days)
        if(!is.null(e) && release_day<=at) {
          actual <- .p_dec(e$qty)
          stock_route <- if("returns_to_stock" %in% names(choice)) choice$returns_to_stock else
            tolower(choice$disposition) %in% c("repair","reuse","refurbish")
          scrap <- .p_dec(.mb_value(e$scrap_qty, "0"))
          if ("scrap_qty" %in% names(e)) meta$scrap_qty <- .p_txt(scrap)
          .p_check(scrap>=0 && actual+scrap<=qty && (identical(stock_route,TRUE) || (identical(stock_route,FALSE) && actual==0)))
          meta$available_qty <- .p_txt(actual); meta$unreleased_qty <- .p_txt(qty-actual-scrap)
          meta$planned_output_day <- release_day
        }
      }
    }
    results[[k]] <- c(result,meta)
  }
  list(items=results)
}

.service_final_buy <- function(scenarios,opening_stock,quantities,unit_cost,shortage_cost,
                               holding_cost,salvage_value,expiry_day,shelf) {
  .p_check(is.list(shelf))
  compare <- if(is.null(shelf$compare_service_capital)) FALSE else shelf$compare_service_capital
  .p_check(.ec_bool(compare))
  at <- .p_day(shelf$order_day); deadline <- .p_day(shelf$last_order_day)
  receipt <- as.double(at)+.p_day(shelf$purchase_lead)
  life <- .p_day(shelf$shelf_life)
  .p_check(life>0)
  expiry <- min(receipt+life,if(is.null(expiry_day)) Inf else .p_day(expiry_day))
  base <- .p_day(opening_stock)
  grid <- sort(vapply(quantities,.p_day,integer(1L)))
  .p_check(length(grid)>0L && !anyDuplicated(grid))
  unit <- .p_dec(unit_cost); loss <- .p_dec(shortage_cost)
  hold <- .p_dec(holding_cost); salvage <- .p_dec(salvage_value)
  disposal <- if(is.null(shelf$disposal_cost)) 0 else .p_dec(shelf$disposal_cost)
  lots <- function(rows,kind) {
    indexed <- .p_named(rows)
    unname(lapply(indexed,function(r) {
      list(at=if(kind==0) 0 else .p_day(r$day),expiry=if(is.null(r$expiry_day)) Inf else .p_day(r$expiry_day),
           kind=kind,id=r$id,qty=.p_day(r$qty))
    }))
  }
  opening <- lots(if(is.null(shelf$opening_lots)) list(list(id="opening",qty=base)) else shelf$opening_lots,0)
  .p_check(sum(vapply(opening,"[[",0.0,"qty"))==base)
  paths <- .p_named(scenarios)
  for(k in names(paths)) {
    r <- paths[[k]]
    demand <- .c_vec(r$demand,parse=.p_day)
    returns <- .c_vec(r$returns,length(demand),parse=.p_day)
    .p_check(length(demand)>0)
    actual <- r$return_lots
    if(is.null(actual)) actual <- lapply(which(returns>0),function(i)
      list(id=paste0("return-",i-1L),day=i-1L,qty=returns[i]))
    arrivals <- lots(actual,1)
    received <- numeric(length(demand))
    for(row in arrivals) {
      .p_check(row$at<length(demand))
      received[row$at+1L] <- received[row$at+1L]+row$qty
    }
    .p_check(all(returns==received))
    paths[[k]] <- list(weight=.p_dec(r$weight),demand=demand,arrivals=arrivals)
  }
  horizons <- unique(vapply(paths,function(r) length(r$demand),0L))
  .p_check(length(horizons)==1L && sum(vapply(paths,"[[",0.0,"weight"))==1e6)
  n <- horizons[1]
  grid <- grid[grid==0 | (at<=deadline && at<n && receipt<n)]
  if(!length(grid)) return(list(status="INFEASIBLE", code="ERR_LAST_ORDER_WINDOW"))
  best <- Inf; alternatives <- list()
  for(q in grid) {
    expected <- 0
    outcomes <- lapply(paths,function(path) {
      combined <- c(opening,path$arrivals,list(list(at=receipt,expiry=expiry,kind=2,id="buy",qty=q)))
      start <- vapply(combined,"[[",0.0,"at")
      end <- vapply(combined,"[[",0.0,"expiry")
      kind <- vapply(combined,"[[",0.0,"kind")
      lot_id <- vapply(combined,"[[","","id")
      left <- vapply(combined,"[[",0.0,"qty")
      issue_order <- order(end,start,kind,lot_id,method="radix")
      missed <- expired <- expired_buy <- stock_days <- 0
      cost <- .p_limit(q*unit)
      for(t in 0:n) {
        expired_now <- which(start<=t & end<=t & left>0)
        waste <- sum(left[expired_now])
        expired <- expired+waste
        expired_buy <- expired_buy+sum(left[expired_now[kind[expired_now]==2]])
        cost <- .p_limit(cost+waste*disposal)
        left[expired_now] <- 0
        if(t==n) break
        need <- path$demand[t+1L]
        for(i in issue_order[start[issue_order]<=t]) {
          take <- min(need,left[i]); need <- need-take; left[i] <- left[i]-take
        }
        missed <- missed+need
        remaining <- sum(left[start<=t])
        stock_days <- stock_days+remaining
        cost <- .p_limit(cost+need*loss+remaining*hold)
      }
      bought <- sum(left[kind==2])
      cost <- .p_limit(cost-bought*salvage)
      expected <<- .p_limit(expected+.p_ratio(cost,path$weight,1e6))
      outcome <- list(unmet=missed,served=sum(path$demand)-missed,ending_stock=sum(left),expired=expired,
           expired_purchase=expired_buy,remaining_purchase=bought,cost=.p_txt(cost))
      if(compare) outcome$inventory_unit_days <- stock_days
      outcome
    })
    alt <- list(qty=q,expected_cost=.p_txt(expected))
    if(compare) {
      weighted <- function(key) sum(vapply(names(paths),function(k) .p_limit(outcomes[[k]][[key]]*paths[[k]]$weight),0.0))
      stock_days <- weighted("inventory_unit_days")
      alt <- c(alt,list(expected_served=.p_txt(weighted("served")),expected_unmet=.p_txt(weighted("unmet")),
         expected_inventory_unit_days=.p_txt(stock_days),inventory_value_days=.p_txt(.p_ratio(stock_days,unit,1e6)),purchase_cash=.p_txt(q*unit)))
    }
    alternatives[[length(alternatives)+1L]] <- alt
    if(expected<best) {
      best <- expected
      answer <- list(qty=q,expected_cost=.p_txt(best),scenarios=outcomes,purchase_cash=.p_txt(q*unit),
                     purchase_day=if(q>0) at,receipt_day=if(q>0) receipt,expiry_day=if(q>0) expiry)
    }
  }
  c(answer,list(alternatives=alternatives))
}
