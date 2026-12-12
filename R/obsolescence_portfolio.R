# Three predeclared policies share the same dated fleet and service events.
.obsolescence_portfolio <- function(p) {
  w <- p$world
  h <- .p_day(w$horizon)
  .p_check(h>0L && (is.null(w$time_unit) || identical(w$time_unit,"month")) &&
             (is.null(w$currency) || identical(w$currency,"EUR")))
  .p_check((is.null(w$known_at) || identical(.p_day(w$known_at),0L)) &&
             (is.null(w$valid_at) || identical(.p_day(w$valid_at),0L)),"ERR_OPENING_SNAPSHOT")
  assets <- .p_named(w$installed_assets)
  revs <- .p_named(w$product_revisions)
  spares <- .p_named(w$spare_types)
  windows <- .p_named(w$retrofit_windows)
  .p_check(length(assets)>0L && length(revs)>0L && length(spares)>0L && setequal(names(spares),names(w$stock)))
  opening <- vapply(w$stock,.p_day,0L)
  expiry <- vapply(spares,function(r) if(is.null(r$expiry_month)) h+1 else .p_day(r$expiry_month),0.0)
  life <- vapply(spares,function(r) if(is.null(r$shelf_life_months)) h+1 else .p_day(r$shelf_life_months),0.0)
  .p_check(all(life>0),"ERR_SHELF_LIFE")
  buckets <- matrix(0,nrow=h+2L,ncol=length(opening),dimnames=list(NULL,names(opening)))
  if(!is.null(p$opening_lots)) for(lot in .p_named(p$opening_lots)) {
      part <- .p_id(lot$spare)
      .p_check(part %in% names(spares),"ERR_OPENING_LOTS")
      end <- min(.p_day(lot$expiry_month),expiry[[part]],h+1)
      buckets[end+1L,part] <- buckets[end+1L,part]+.p_day(lot$qty)
  }
  for(part in names(opening)) {
      remaining <- opening[[part]]-sum(buckets[,part])
      .p_check(remaining>=0 && (is.null(spares[[part]]$shelf_life_months) || remaining==0),"ERR_OPENING_LOTS")
      end <- min(expiry[[part]],h+1)
      buckets[end+1L,part] <- buckets[end+1L,part]+remaining
  }
  for (r in revs) {
    .p_check(r$spare %in% names(spares) && (is.null(r$successor) || (r$successor %in% names(revs) && r$successor!=r$id)))
    for (f in c("software_support_end","hardware_retire","last_buy_month")) .p_day(r[[f]])
    for (f in c("replacement_cost_eur","spare_cost_eur")) .p_dec(r[[f]])
  }
  original <- vapply(assets,function(a) .p_id(a$revision),"")
  .p_check(all(original %in% names(revs)))
  required <- matrix(!("service_obligations" %in% names(p)),nrow=length(assets),ncol=h,
                     dimnames=list(names(assets),NULL))
  if ("service_obligations" %in% names(p)) for (period in .p_named(p$service_obligations)) {
    first <- .p_day(period$start_month)
    end <- .p_day(period$end_month)
    k <- .p_id(period$asset)
    .p_check(k %in% names(assets) && first<end && end<=h,"ERR_SERVICE_INTERVAL")
    ticks <- seq.int(first+1L,end)
    .p_check(!any(required[k,ticks]),"ERR_OVERLAPPING_SERVICE")
    required[k,ticks] <- TRUE
  }
  intervals <- function(mask) {
    changes <- diff(c(0L,as.integer(mask),0L))
    starts <- which(changes==1L)-1L
    ends <- which(changes== -1L)-1L
    lapply(seq_along(starts),function(j) as.list(c(starts[j],ends[j])))
  }
  for (win in windows) {
    .p_check(.p_day(win$duration_months)>0L)
    .p_day(win$start_month)
    .p_day(win$installation_slots)
  }
  interruptions <- if (is.null(p$window_interruptions)) list() else .p_named(p$window_interruptions)
  for (z in interruptions) {
    win <- windows[[z$window]]
    .p_check(!is.null(win) && .p_day(z$period)>=win$start_month && z$period<win$start_month+win$duration_months &&
             .p_day(z$known_from)>=z$period)
    .p_day(z$lost_slots)
  }
  quals <- .p_named(p$qualifications)
  for (q in quals) {
    .p_check(q$from_revision %in% names(revs) && q$to_revision %in% names(revs) &&
             (.ec_bool(q$qualified) || is.null(q$qualified)) && .p_day(q$valid_to)>.p_day(q$valid_from))
    .p_day(q$known_from)
  }
  approved <- function(old,new,period,known) {
    visible <- Filter(function(q) q$from_revision==old && q$to_revision==new && q$known_from<=known &&
                        q$valid_from<=period && period<q$valid_to,quals)
    if (!length(visible)) return(FALSE)
    ix <- vapply(visible,function(q) q$valid_from,0.0)
    visible <- visible[ix==max(ix)]
    ix <- vapply(visible,function(q) q$known_from,0.0)
    all(vapply(visible[ix==max(ix)],function(q) isTRUE(q$qualified),FALSE))
  }
  updates <- if (is.null(p$support_updates)) list() else .p_named(p$support_updates)
  if (length(updates)) {
    for (u in updates) {
      .p_check(identical(u$field,"software_support_end") && u$entity %in% names(revs))
      for(f in c("valid_from","known_from","value")) .p_day(u[[f]])
    }
    dates <- data.frame(id=vapply(updates,"[[","","entity"),valid=vapply(updates,"[[",0.0,"valid_from"),
                        known=vapply(updates,"[[",0.0,"known_from"))
    .p_check(!anyDuplicated(dates),"ERR_SUPPORT_CONFLICT")
    updates <- updates[order(dates$valid,dates$known)]
  }
  .p_check(is.list(p$failures))
  events <- lapply(seq_along(p$failures),function(i) {
    e <- p$failures[[i]]
    if(is.null(e$id)) e$id <- sprintf("event-%06d",i)
    .p_check(e$asset %in% names(assets) && .p_day(e$period)<h && .p_day(e$known_from)>=e$period)
    .p_day(e$spare_failures)
    e
  })
  events <- .p_named(events)
  event_order <- if(length(events)) names(events)[order(vapply(events,"[[",0.0,"period"),names(events),method="radix")] else character()
  policies <- c("last_buy","retrofit","repair")
  if("combined" %in% names(p$purchases)) policies <- c(policies,"combined")
  .p_check(setequal(names(p$purchases),policies))
  orders <- lapply(p$purchases,function(rows) {
    sorted <- .p_named(rows)
    for (o in sorted) {
      .p_check(o$revision %in% names(revs) && .p_day(o$month)<h && .p_day(o$qty)>0L)
      if(!is.null(o$lead_months)) .p_day(o$lead_months)
    }
    if (!length(sorted)) return(list())
    sorted[order(vapply(sorted,"[[",0.0,"month"),names(sorted),method="radix")]
  })
  capacity <- vapply(p$repair$capacity,.p_day,0L)
  lead <- .p_day(p$repair$lead_months)
  .p_check(lead>0L && length(capacity)==h)
  rates <- vapply(c("service_cost_eur","unserved_cost_eur","unsupported_month_eur","holding_unit_month_eur"),
                  function(f) .p_dec(p$economics[[f]]),0.0)
  repair_rate <- .p_dec(p$repair$unit_cost_eur)
  .p_check(setequal(names(p$economics$salvage_unit_eur),names(spares)))
  salvage <- vapply(p$economics$salvage_unit_eur,.p_dec,0.0)
  support_base <- vapply(revs,"[[",0.0,"software_support_end")
  retire <- vapply(revs,"[[",0.0,"hardware_retire")
    disposal <- if(is.null(p$economics$disposal_per_exchange_eur)) 0 else .p_dec(p$economics$disposal_per_exchange_eur)
  opening_cash <- if(is.null(p$economics$opening_cash_eur)) 0 else .p_dec(p$economics$opening_cash_eur)
  receipts <- numeric(h)
  if(!is.null(p$economics$cash_receipts)) for(entry in .p_named(p$economics$cash_receipts)) {
      month <- .p_day(entry$month)
      .p_check(month<h,"ERR_CASH_HORIZON")
      receipts[month+1L] <- .p_limit(receipts[month+1L]+.p_dec(entry$amount_eur))
  }
  replay <- function(policy) {
    mounted <- original
    provided <- required & FALSE
    stock <- opening
    zeros <- stats::setNames(numeric(length(stock)),names(stock))
    layers <- buckets
    expired <- zeros
    cores <- bought <- received <- issued <- started <- restored <- zeros
    arrivals <- returns <- matrix(0,nrow=h,ncol=length(stock),dimnames=list(NULL,names(stock)))
    active <- integer()
    completed <- character()
    ledger <- list()
    work <- purchasing <- months <- list()
    costs <- stats::setNames(numeric(7L),c("purchases","installation","repairs","service","unserved","unsupported","holding"))
    cash_trace <- list()
    paid <- peak <- 0
    balance <- opening_cash
    for(t in seq_len(h)-1L) {
      support <- support_base
      for(u in updates) if(max(u$valid_from,u$known_from)<=t) support[u$entity] <- u$value
      slots <- vapply(windows,function(win) max(0,win$installation_slots-
          sum(vapply(interruptions,function(z) if(z$window==win$id && z$known_from<=t) z$lost_slots else 0,0.0))),0.0)
      for(k in .p_sort(names(active))) {
        i <- active[[k]]
        j <- work[[i]]
        interrupted <- j$slot>slots[[j$window]]
        if(interrupted || !approved(j$from_revision,j$to_revision,t,t)) {
          work[[i]]$status <- if(interrupted) "window_interrupted" else "revoked"
          work[[i]]$decision_month <- t
          active <- active[names(active)!=k]
        } else if(t==j$finish) {
          mounted[[k]] <- j$to_revision
          completed <- c(completed,k)
          work[[i]]$status <- "completed"
          active <- active[names(active)!=k]
        }
      }
      if(policy %in% c("retrofit","combined")) for(wid in .p_sort(names(windows))) {
        win <- windows[[wid]]
        finish <- t+win$duration_months
        if(win$start_month!=t || finish>=h) next
        from <- unique(mounted)
        qual <- vapply(from,function(old) {
          new <- revs[[old]]$successor
          !is.null(new) && finish<=retire[[old]] && finish<retire[[new]] &&
            all(vapply(t:finish,function(d) approved(old,new,d,t),FALSE))
        },FALSE)
        ids <- names(mounted)[mounted %in% from[qual] & !(names(mounted) %in% c(names(active),completed))]
        ids <- ids[order(support[mounted[ids]],retire[mounted[ids]],ids,method="radix")]
        ids <- utils::head(ids,slots[[wid]])
        for(slot in seq_along(ids)) {
          k <- ids[[slot]]
          old <- mounted[[k]]
          work[[length(work)+1L]] <- list(asset=k,window=wid,from_revision=old,to_revision=revs[[old]]$successor,
                                         start=t,finish=finish,slot=slot,status="started")
          active[k] <- length(work)
          costs["installation"] <- costs["installation"]+.p_dec(revs[[old]]$replacement_cost_eur)
        }
      }
      for(o in orders[[policy]]) {
        if(o$month!=t) next
        r <- revs[[o$revision]]
        part <- r$spare
        arrival <- t+if(is.null(o$lead_months)) 0 else o$lead_months
        accepted <- t<=r$last_buy_month
        purchasing[[length(purchasing)+1L]] <- list(id=o$id,month=t,spare=part,qty=o$qty,
                       arrival=if(accepted) arrival else NULL,status=if(accepted) "ordered" else "closed")
        if (accepted) {
          bought[part] <- bought[part]+o$qty
          costs["purchases"] <- costs["purchases"]+o$qty*.p_dec(r$spare_cost_eur)
          if(arrival<h) arrivals[arrival+1L,part] <- arrivals[arrival+1L,part]+o$qty
        }
      }
      stock <- stock+arrivals[t+1L,]+returns[t+1L,]
      for(part in names(stock)) {
          end <- min(t+life[[part]],expiry[[part]],h+1)
          layers[end+1L,part] <- layers[end+1L,part]+arrivals[t+1L,part]+returns[t+1L,part]
          drop <- sum(layers[seq_len(t+1L),part])
          stock[[part]] <- stock[[part]]-drop
          expired[[part]] <- expired[[part]]+drop
          layers[seq_len(t+1L),part] <- 0
      }
      received <- received+arrivals[t+1L,]
      restored <- restored+returns[t+1L,]
      demand <- served <- 0
      for(k in event_order) {
        e <- events[[k]]
        if(e$period==t) ledger[[k]] <- list(asset=e$asset,period=e$period,known_from=e$known_from,qty=e$spare_failures,
            occurrence_revision=mounted[[e$asset]],service_revision=NULL,spare=NULL,served=0L,status="not_reported_by_horizon")
        if(e$known_from!=t) next
        old <- mounted[[e$asset]]
        r <- revs[[old]]
        part <- r$spare
        alive <- t<r$hardware_retire
        n <- if(alive) min(stock[[part]],e$spare_failures) else 0
        ledger[[k]]$service_revision <- old
        ledger[[k]]$spare <- part
        ledger[[k]]$served <- n
        ledger[[k]]$status <- if(n==e$spare_failures) "served" else if(alive) "short" else "retired"
        left <- n
        for(i in which(layers[,part]>0)) {
            if(!left) break
            used <- min(left,layers[i,part])
            layers[i,part] <- layers[i,part]-used
            left <- left-used
        }
        stock[part] <- stock[part]-n
        issued[part] <- issued[part]+n
        cores[part] <- cores[part]+n
        demand <- demand+e$spare_failures
        served <- served+n
      }
      if(policy %in% c("repair","combined")) {
        slots <- capacity[[t+1L]]
        for(part in .p_sort(names(cores))) {
          n <- min(slots,cores[[part]])
          cores[part] <- cores[part]-n
          slots <- slots-n
          started[part] <- started[part]+n
          if(t+lead<h) returns[t+lead+1L,part] <- returns[t+lead+1L,part]+n
          costs["repairs"] <- costs["repairs"]+n*repair_rate
        }
      }
      unsupported <- sum(support[mounted]<t & t<retire[mounted])
      retired <- sum(t>=retire[mounted])
      on_hand <- sum(stock)
      costs["holding"] <- costs["holding"]+on_hand*rates["holding_unit_month_eur"]
      costs["unsupported"] <- costs["unsupported"]+unsupported*rates["unsupported_month_eur"]
      costs["service"] <- costs["service"]+served*rates["service_cost_eur"]
      provided[,t+1L] <- required[,t+1L] & t<=support[mounted] & t<retire[mounted]
      incurred <- .p_limit(sum(costs[c("purchases","installation","repairs","service")])+length(completed)*disposal)
      balance <- .p_limit(balance+receipts[t+1L]-(incurred-paid))
      cash_trace[[t+1L]] <- list(month=t,outflow=.p_txt(incurred-paid),inflow=.p_txt(receipts[t+1L]),
                                 balance=.p_txt(balance))
      paid <- incurred
      peak <- max(peak,-balance)
      months[[t+1L]] <- list(month=t,reported=demand,served=served,required_assets=sum(required[,t+1L]),
                              provided_assets=sum(provided[,t+1L]),unsupported_assets=unsupported,
                              retired_assets=retired,on_hand=on_hand)
    }
    total <- sum(vapply(ledger,"[[",0.0,"qty"))
    served <- sum(vapply(ledger,"[[",0.0,"served"))
    costs["disposal"] <- length(completed)*disposal
    costs["unserved"] <- (total-served)*rates["unserved_cost_eur"]
    expired <- expired+layers[h+1L,names(stock)]
    stock <- stock-layers[h+1L,names(stock)]
    costs["terminal_credit"] <- -sum(stock*salvage[names(stock)])
    trace <- lapply(seq_len(h)-1L,function(t) {
      values <- Filter(function(e) e$period==t,ledger)
      list(day=t,demand=sum(vapply(values,"[[",0.0,"qty")),immediate=sum(vapply(values,"[[",0.0,"served")))
    })
    metrics <- .wf_value(inventory_service_metrics(trace,as.list(seq_len(h)-1L),TRUE))
    parts <- lapply(names(stock),function(k) list(opening=opening[[k]],ordered=bought[[k]],received=received[[k]],
      issued=issued[[k]],repair_started=started[[k]],repair_returned=restored[[k]],unused_cores=cores[[k]],closing=stock[[k]]))
    names(parts) <- names(stock)
    if(any(vapply(spares,function(r) !is.null(r$expiry_month) || !is.null(r$shelf_life_months),FALSE)) || any(expired>0))
        for(k in names(stock)) parts[[k]]$expired <- unname(expired[k])
    ids <- names(assets)[rowSums(required)>0L]
    service <- stats::setNames(lapply(ids,function(k)
      list(required_ranges=intervals(required[k,]),provided_ranges=intervals(provided[k,]))),ids)
    list(asset_service=service,required_asset_months=sum(required),provided_asset_months=sum(provided),
         missing_asset_months=sum(required)-sum(provided),demand=total,served=served,
         unserved=total-served,installations=length(completed),repairs_started=sum(started),
         repairs_completed=sum(restored),fully_served_occurrence_months=metrics$shortage_free_complete_cycles,
         unsupported_asset_months=sum(vapply(months,"[[",0.0,"unsupported_assets")),
         retired_asset_months=sum(vapply(months,"[[",0.0,"retired_assets")),
         peak_funding=.p_txt(peak),cash_trace=cash_trace,
         costs=lapply(costs,.p_txt),total_cost=.p_txt(sum(costs)),events=if(length(ledger)) ledger else stats::setNames(list(),character()),
         months=months,work=work,orders=purchasing,parts=parts,closing_stock=as.list(stock))
  }
  results <- stats::setNames(lapply(policies,replay),policies)
  full <- policies[vapply(results,function(r) r$unserved==0 && r$missing_asset_months==0,FALSE)]
  best <- if(length(full)) full[order(vapply(results[full],function(r) .p_dec(r$total_cost,FALSE),0.0),full,method="radix")][1L]
  comparisons <- lapply(utils::combn(policies,2L,simplify=FALSE),function(pair) {
    a <- results[[pair[1L]]]
    b <- results[[pair[2L]]]
    same_events <- all(vapply(names(a$events),function(k) a$events[[k]]$served==b$events[[k]]$served,FALSE))
    same_assets <- identical(a$asset_service,b$asset_service)
    list(left=pair[1L],right=pair[2L],same_event_service=same_events,same_asset_service=same_assets,
         same_service=same_events && same_assets,
         cost_difference=.p_txt(.p_dec(b$total_cost,FALSE)-.p_dec(a$total_cost,FALSE)))
  })
  list(policies=results,comparisons=comparisons,full_service_policies=as.list(full),cheapest_full_service=best)
}
