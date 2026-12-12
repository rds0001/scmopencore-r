# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_arc <- function(id, src, dst, cap, cost) list(id=id,from=src,to=dst,capacity=cap,cost=cost)

network_facility_location <- function(sites, demand, lanes,transition=NULL,horizon_periods=NULL) {
  inp <- as.list(environment())
  .p_seed("network.facility_location", inp, function() {
    if(!is.null(transition)) {
      .p_check(is.null(horizon_periods) || horizon_periods==transition$horizon,'ERR_OPERATING_HORIZON')
      return(.nc_transition(sites,demand,lanes,transition))
    }
    sites <- .p_named(sites)
    terms <- .nc_terms(sites,.mb_value(horizon_periods,1))
    .p_check(length(sites)<=16L)
    links <- .p_named(lanes)
    req <- .p_map(demand,.p_day)
    total <- sum(unlist(req))
    capacity <- vapply(sites,function(s) .p_day(s$capacity),0L)
    fixed <- vapply(sites,function(s) .p_dec(s$fixed_cost),0)
    must <- vapply(sites,function(s) {
      if (!"mandatory_open" %in% names(s)) return(FALSE)
      .p_check(is.logical(s$mandatory_open) && length(s$mandatory_open)==1L && !is.na(s$mandatory_open))
      s$mandatory_open
    },TRUE)
    for (r in links) {
      .p_check(r$site %in% names(sites) && r$customer %in% names(req))
      if ("eligible" %in% names(r)) .p_check(identical(r$eligible, TRUE) || identical(r$eligible, FALSE))
      .p_day(r$capacity)
      .p_dec(r$unit_cost)
    }
    optional <- .p_sort(names(sites)[!must])
    modules <- list()
    expanded <- any(vapply(sites,function(r) any(c("capacity_modules","flexible_capacity") %in% names(r)),TRUE))
    flex <- vapply(sites,function(r) if (is.null(r$flexible_capacity)) 0L else .p_day(r$flexible_capacity),0L)
    rate <- vapply(sites,function(r) {
      if (!is.null(r$flexible_unit_cost)) return(.p_dec(r$flexible_unit_cost))
      .p_check(is.null(r$flexible_capacity) || .p_day(r$flexible_capacity)==0L)
      0
    },0)
    for (site in .p_sort(names(sites))) {
      if (!"capacity_modules" %in% names(sites[[site]])) next
      rows <- .p_named(sites[[site]]$capacity_modules)
      for (id in .p_sort(names(rows))) {
        r <- rows[[id]]
        modules[[length(modules)+1L]] <- list(site=site,id=id,capacity=.p_day(r$capacity),cost=.p_dec(r$cost))
      }
    }
    bits <- length(optional)+length(modules)
    .p_check(bits<=16L,"ERR_ENUMERATION_LIMIT")
    best_modules <- character()
    best <- Inf
    chosen <- NULL
    out <- NULL
    dst <- stats::setNames(req,paste0("c:",names(req)))
    for (mask in seq.int(0,2^bits-1)) {
      active <- .p_sort(c(names(sites)[must], optional[as.logical(intToBits(mask)[seq_along(optional)])]))
      flags <- as.logical(intToBits(mask)[length(optional)+seq_along(modules)])
      bought <- modules[flags]
      if (any(vapply(bought,function(m) !(m$site %in% active),TRUE))) next
      if(!all(terms$allowed[active])) next
      closing <- sum(terms$close[active]);salvage <- sum(terms$value[active])
      installed <- capacity
      for (m in bought) installed[[m$site]] <- as.double(installed[[m$site]])+m$capacity
      if (sum(installed[active])+sum(flex[active]) < total) next
      arcs <- lapply(active,function(id) .c_arc(paste0("s:",id),"root",paste0("s:",id),installed[[id]],"0"))
      for (s in active[flex[active]>0]) arcs[[length(arcs)+1L]] <- .c_arc(
        paste0("x:",s),"root",paste0("s:",s),flex[[s]],.p_txt(rate[[s]]))
      for (id in names(links)) {
        r <- links[[id]]
        if (r$site %in% active && !identical(r$eligible, FALSE)) arcs[[length(arcs)+1L]] <- .c_arc(paste0("l:",id),paste0("s:",r$site),
            paste0("c:",r$customer),r$capacity,r$unit_cost)
      }
      flow <- network_min_cost_flow(list(root=total),dst,arcs)
      if (flow$status!="OK") {
        if (identical(flow$value$code,"ERR_INFEASIBLE_FLOW")) next
        return(list(status=flow$status,code=flow$value$code))
      }
      module_cost <- .p_limit(sum(vapply(bought,"[[",0,"cost")))
      cost <- .p_limit(sum(fixed[active])+module_cost)
      freight <- .p_dec(flow$value$cost)
      value <- .p_limit(cost+freight+closing-salvage)
      module_ids <- sprintf("%02d",which(flags))
      if (value < best || (value == best && (.p_path_before(active,chosen) ||
          (identical(active,chosen) && .p_path_before(module_ids,best_modules))))) {
        result <- lapply(names(links),function(id) .c_get(flow$value$flow,paste0("l:",id)))
        out <- list(open_sites=as.list(active), flow=stats::setNames(result,names(links)),
                    fixed_cost=.p_txt(cost), transport_cost=.p_txt(freight), total_cost=.p_txt(value))
        if(terms$audit || !is.null(horizon_periods)) out <- c(out,.nc_certificate(value,closing,salvage))
        if (expanded) {
          chosen_modules <- lapply(active,function(s) as.list(vapply(Filter(function(m) m$site==s,bought),"[[","","id")))
          units <- vapply(active,function(s) .c_get(flow$value$flow,paste0("x:",s)),0)
          flexcost <- .p_limit(sum(units*rate[active]))
          out$capacity_modules <- stats::setNames(chosen_modules,active)
          out$module_cost <- .p_txt(module_cost)
          out$flexible_units <- as.list(units)
          out$flexible_cost <- .p_txt(flexcost)
          out$transport_cost <- .p_txt(freight-flexcost)
        }
        best_modules <- module_ids
        best <- value
        chosen <- active
      }
    }
    if (is.null(out)) list(status="INFEASIBLE",code="ERR_FACILITY_INFEASIBLE") else out
  })
}

network_transport_plan <- function(nodes, supply, demand, departures, horizon_day, holding_cost = "0",
                                   in_transit = list(), handling_days = NULL,shared_capacity=NULL,as_of_day=NULL) {
  inp <- as.list(environment())
  .p_seed("network.transport_plan",inp,function() {
    end <- .p_day(horizon_day)
    ids <- vapply(nodes,.p_id,"")
    .p_check(!anyDuplicated(ids))
    label <- function(k,t) paste0(t,":",k)
    balances <- function(rows) {
      out <- stats::setNames(list(),character())
      for (r in .p_named(rows)) {
        d <- .p_day(r$day)
        .p_check(r$node %in% ids && d<=end)
        key <- label(r$node,d)
        out[[key]] <- .p_limit(.c_get(out,key)+.p_day(r$qty))
      }
      out
    }
    calendars <- lapply(handling_days,function(x) vapply(x,.p_day,0L))
    .p_check(all(names(calendars) %in% ids) && all(unlist(calendars)<=end))
    incoming <- .p_named(in_transit)
    stock <- .p_named(supply)
    .p_check(!length(intersect(names(incoming),names(stock))),"ERR_DUPLICATE_ID")
    rows <- c(stock,incoming)
    released <- ledger <- list()
    pending <- unavailable <- character()
    locked_days <- 0
    for (key in names(rows)) {
      r <- rows[[key]]
      fixed <- key %in% names(incoming)
      node <- .p_id(if (fixed) r$destination else r$node)
      arrival <- .p_day(if (fixed) r$arrival_day else r$day)
      q <- .p_day(r$qty)
      .p_check(node %in% ids && arrival<=end)
      has_clearance <- "clearance_day" %in% names(r)
      if (has_clearance && is.null(r$clearance_day) && q>0) {
        pending <- c(pending,key)
        next
      }
      ready <- if (is.null(r$clearance_day)) arrival else max(arrival,.p_day(r$clearance_day))
      if (fixed && node %in% names(calendars)) {
        dates <- calendars[[node]]
        ready <- min(c(end+1,dates[dates>=ready]))
      }
      if (ready>end && q>0) {
        unavailable <- c(unavailable,key)
        next
      }
      released[[key]] <- list(id=key,node=node,day=min(ready,end),qty=q)
      if (fixed || has_clearance) {
        ledger[[key]] <- list(node=node,arrival_day=arrival,available_day=ready,qty=q)
        locked_days <- .p_limit(locked_days+as.double(q)*(ready-arrival))
      }
    }
    need <- balances(demand)
    cap <- sum(vapply(rows,function(r) .p_day(r$qty),0L))
    .p_check(cap==sum(unlist(need)),"ERR_FLOW_BALANCE")
    if (length(unavailable)) return(list(status="INFEASIBLE",code="ERR_RELEASE_AFTER_HORIZON",
                                         receipt_ids=as.list(.p_sort(unavailable))))
    if (length(pending)) return(list(status="UNDETERMINED",code="ERR_CLEARANCE_UNKNOWN",
                                     receipt_ids=as.list(.p_sort(pending))))
    start <- balances(released)
    rate <- .p_dec(holding_cost)
    hold <- .p_txt(rate)
    arcs <- list()
    for (id in ids) for (d in seq_len(end)-1L) arcs[[length(arcs)+1L]] <-
      .c_arc(paste0("h:",label(id,d)),label(id,d),label(id,d+1L),cap,hold)
    links <- .p_named(departures)
    terms <- any(vapply(links,function(r) any(c('minimum_qty','booking_cutoff_day','fixed_cost') %in% names(r)),TRUE))
    origin <- if(!is.null(as_of_day)) .p_day(as_of_day)
    for (id in names(links)) {
      r <- links[[id]]
      first <- .p_day(r$departure_day)
      last <- .p_day(r$arrival_day)
      .p_check(r$from %in% ids && r$to %in% ids && first < last && last<=end)
      open <- (!(r$from %in% names(calendars)) || first %in% calendars[[r$from]]) &&
              (!(r$to %in% names(calendars)) || last %in% calendars[[r$to]])
      if('eligible' %in% names(r)) { .p_check(.ec_bool(r$eligible),'ERR_DEPARTURE_ELIGIBILITY');open <- open && r$eligible }
      if('booking_cutoff_day' %in% names(r)) {
        cut <- .p_day(r$booking_cutoff_day)
        .p_check(cut<=first && !is.null(origin),'ERR_BOOKING_CUTOFF')
        open <- open && origin<=cut
      }
      if(!is.null(origin)) open <- open && origin<=first
      capacity <- .p_day(r$capacity)
      arcs[[length(arcs)+1L]] <- .c_arc(paste0("d:",id),label(r$from,first),label(r$to,last),
                                        if (open) capacity else 0,.p_txt(.p_dec(r$unit_cost)))
    }
    plan <- if(is.null(shared_capacity) && !terms) network_min_cost_flow(start,need,arcs) else .nc_shared_flow(start,need,arcs,links,.mb_value(shared_capacity,list()))
    if (plan$status!="OK") return(list(status=plan$status,code=plan$value$code))
    flows <- plan$value$flow
    by_lane <- lapply(names(links),function(id) flows[[paste0("d:",id)]])
    closing <- lapply(ids,function(id) lapply(seq_len(end)-1L,function(d) flows[[paste0("h:",label(id,d))]]))
    out <- list(departures=stats::setNames(by_lane,names(links)),closing_stock=stats::setNames(closing,ids),
                total_cost=plan$value$cost)
    if(terms) {
      active <- .p_sort(names(links)[unlist(by_lane)>0]);out$activated_departures <- as.list(active)
      out$fixed_departure_cost <- .p_txt(sum(vapply(links[active],function(r).p_dec(.mb_value(r$fixed_cost,0)),0)))
    }
    if(!is.null(shared_capacity)) out$shared_usage <- plan$value$shared_usage
    if (length(ledger)) {
      restricted <- .p_limit(rate*locked_days)
      out$restricted_holding_cost <- .p_txt(restricted)
      out$total_cost <- .p_txt(.p_limit(.p_dec(out$total_cost)+restricted))
      out$receipt_availability <- ledger
    }
    out
  })
}

.c_plan_before <- function(a,b) {
  for (i in seq_len(min(length(a),length(b)))) {
    if (!identical(a[[i]],b[[i]])) return(.p_path_before(a[[i]],b[[i]]))
  }
  length(a)<length(b)
}

network_load_consolidation <- function(shipments, weight_capacity=NULL, volume_capacity=NULL, fixed_cost=NULL, wait_cost_per_day="0",
                                       pallet_positions=NULL, stack_limits=NULL, container_types=NULL) {
  inp <- as.list(environment())
  .p_seed("network.load_consolidation",inp,function() {
    rows <- .p_named(shipments)
    ids <- .p_sort(names(rows))
    n <- length(ids)
    .p_check(n<=16L)
    rows <- rows[ids]
    weight <- vapply(rows,function(r) .p_dec(r$weight),0)
    vol <- vapply(rows,function(r) .p_dec(r$volume),0)
    start <- vapply(rows,function(r) .p_day(r$ready_day),0L)
    end <- vapply(rows,function(r) .p_day(r$latest_day),0L)
    excludes <- lapply(rows,function(r) vapply(r$incompatible,.p_id,""))
    .p_check(all(start <= end) && all(unlist(excludes,use.names=FALSE) %in% ids))
    if(is.null(container_types)) {
      .p_check(!is.null(weight_capacity) && !is.null(volume_capacity) && !is.null(fixed_cost),"ERR_CONTAINER_TYPE")
      wc <- .p_dec(weight_capacity);vc <- .p_dec(volume_capacity);fee <- .p_dec(fixed_cost)
    } else {wc <- vc <- Inf;fee <- 0}
    rate <- .p_dec(wait_cost_per_day)
    layers <- vapply(stack_limits,.p_day,0L)
    .p_check(all(layers>=1L))
    if (length(layers)) .p_check(!is.null(names(layers)) && all(nzchar(names(layers))))
    classes <- vapply(rows,function(r) if (is.null(r$stack_class)) "" else .p_id(r$stack_class),"")
    .p_check(all(classes=="" | classes %in% names(layers)))
    .p_check(!is.null(pallet_positions) || (!length(layers) && all(classes=="")))
    positions <- if (!is.null(pallet_positions)) .p_day(pallet_positions)
    occupied <- function(group) {
      selected <- classes[group]
      stacks <- table(selected[nzchar(selected)])
      sum(!nzchar(selected)) + sum(ceiling(as.numeric(stacks)/layers[names(stacks)]))
    }
    maxmask <- as.integer(2^n-1)
    groups <- vector("list",maxmask)
    for (mask in seq_len(maxmask)) {
      members <- ids[as.logical(intToBits(mask)[seq_len(n)])]
      if (!is.null(positions) && occupied(members)>positions) next
      day <- max(start[members])
      if (sum(weight[members])>wc || sum(vol[members])>vc || any(day > end[members]) ||
          length(intersect(unlist(excludes[members],use.names=FALSE),members))) next
      groups[[mask]] <- list(members=members,cost=.p_limit(fee+rate*sum(day-start[members])),day=day)
    }
    if(!is.null(container_types)) return(.nc_typed_loads(container_types,groups,weight,vol,positions,occupied,maxmask))
    costs <- c(0,rep(Inf,maxmask))
    schedules <- vector("list",maxmask+1L)
    schedules[[1L]] <- list()
    for (mask in seq_len(maxmask)) {
      first <- bitwAnd(mask,-mask)
      part <- mask
      while (part>0L) {
        group <- groups[[part]]
        rest <- bitwXor(mask,part)
        if (!is.null(group) && bitwAnd(part,first)!=0L && is.finite(costs[rest+1L])) {
          cost <- .p_limit(costs[rest+1L]+group$cost)
          candidate <- c(list(group$members),schedules[[rest+1L]])
          if (cost < costs[mask+1L] || (cost==costs[mask+1L] && .c_plan_before(candidate,schedules[[mask+1L]]))) {
            costs[mask+1L] <- cost
            schedules[[mask+1L]] <- candidate
          }
        }
        part <- bitwAnd(mask,part-1L)
      }
    }
    if (!is.finite(costs[maxmask+1L])) return(list(status="INFEASIBLE",code="ERR_LOAD_LIMITS"))
    loads <- lapply(schedules[[maxmask+1L]],function(g) list(shipments=as.list(g),departure_day=max(start[g])))
    if (!is.null(positions)) loads <- lapply(loads,function(load) {
      load$occupied_positions <- occupied(unlist(load$shipments))
      load
    })
    list(loads=loads,total_cost=.p_txt(costs[maxmask+1L]),
         geometry=if (is.null(positions)) "NOT_CHECKED" else "STANDARD_PALLET_POSITIONS")
  })
}

network_vehicle_routes <- function(stops, vehicles, travel_time, distance, pairs = list(), method = "exact",
                                   cargo_conflicts=NULL) {
  inp <- as.list(environment())
  .p_seed("network.vehicle_routes",inp,function() {
    requests <- .p_named(stops)
    ids <- .p_sort(names(requests))
    .p_check(method %in% c("exact","insertion") && (method=="insertion" || length(ids)<=9L))
    n <- length(ids)
    measure <- any(vapply(requests,function(r) "volume_change" %in% names(r),TRUE)) ||
               any(vapply(vehicles,function(v) any(c("initial_volume","volume_capacity") %in% names(v)),TRUE))
    data <- lapply(requests[ids],function(r) {
      .p_check(!measure || "volume_change" %in% names(r),"ERR_VOLUME_PROFILE")
      lo <- .p_day(r$earliest)
      hi <- .p_day(r$latest)
      .p_check(lo<=hi)
      list(loc=.p_id(r$location),lo=lo,hi=hi,duration=.p_day(r$duration),delta=.p_dec(r$load_change,FALSE),dv=if(measure) .p_dec(r$volume_change,FALSE) else 0)
    })
    trucks <- .p_named(vehicles)
    for(k in names(trucks)) {
      v <- trucks[[k]]
      trucks[[k]]$rests <- .nc_breaks(v)
      .p_check(!measure || all(c("initial_volume","volume_capacity") %in% names(v)),"ERR_VOLUME_PROFILE")
      trucks[[k]]$vol_open <- if(measure) .p_dec(v$initial_volume) else 0
      trucks[[k]]$vol_cap <- if(measure) .p_dec(v$volume_capacity) else 0
      .p_check(trucks[[k]]$vol_open<=trucks[[k]]$vol_cap)
    }
    details <- function(out) {
      if(measure || any(vapply(trucks,function(v) length(v$rests)>0L,TRUE))) out$route_trace <- .nc_trace(if(is.null(out$routes)) out$partial_routes else out$routes,requests,trucks,travel_time)
      out
    }
    eligible <- lapply(requests[ids], function(r) {
      ids <- if (!"eligible_vehicles" %in% names(r)) names(trucks) else vapply(r$eligible_vehicles,.p_id,"")
      .p_check(all(ids %in% names(trucks)))
      ids
    })
    materials <- lapply(requests[ids], function(r) .p_map(r$consumables,.p_dec))
    paired <- integer(n)
    pick <- logical(n)
    for (pair in pairs) {
      ji <- match(vapply(pair,.p_id,""),ids)
      .p_check(length(ji)==2L && !anyNA(ji) && !anyDuplicated(ji) && all(paired[ji]==0))
      paired[ji] <- rev(ji)
      pick[ji[1L]] <- TRUE
    }
    if(measure) for(i in which(pick)) {
      p <- data[[i]];d <- data[[paired[i]]]
      .p_check(p$delta>=0 && d$delta == -p$delta && p$dv>=0 && d$dv == -p$dv,"ERR_CONSIGNMENT_QUANTITY")
    }
    conflicts <- vector("list",n)
    if (!is.null(cargo_conflicts)) {
      for (i in which(pick)) .p_check(data[[i]]$delta>0 && data[[paired[i]]]$delta == -data[[i]]$delta,
                                     "ERR_CONSIGNMENT_QUANTITY")
      for (pair in cargo_conflicts) {
        idx <- match(unlist(pair,use.names=FALSE),ids)
        .p_check(length(idx)==2L && !anyNA(idx) && idx[1]!=idx[2] && all(pick[idx]),"ERR_CARGO_CONFLICT")
        conflicts[[idx[1]]] <- union(conflicts[[idx[1]]],idx[2])
        conflicts[[idx[2]]] <- union(conflicts[[idx[2]]],idx[1])
      }
    }
    if (method=="insertion") return(details(.c_insert_routes(ids,data,trucks,eligible,materials,paired,pick,travel_time,distance,conflicts)))
    bit <- 2^(seq_len(n)-1L)
    states <- list("0"=list(cost=0,routes=list()))
    # Shortest feasible sequence for each subset on one vehicle, then disjoint fleet assignment.
    for (truck in .p_sort(names(trucks))) {
      v <- trucks[[truck]]
      depot <- .p_id(v$depot)
      start <- .p_day(v$shift_start)
      end <- .p_day(v$shift_end)
      initial <- .p_dec(v$initial_load)
      cap <- .p_dec(v$capacity)
      .p_check(start <= end && initial <= cap)
      options <- list("0"=list(cost=0,route=character()))
      extend <- function(loc,now,load,volume,cost,route,visited,mask,stores) {
        for (i in which(!visited)) {
          if (!truck %in% eligible[[i]]) next
          use <- materials[[i]]
          if (any(vapply(names(use),function(k) use[[k]] > .c_get(stores,k),TRUE))) next
          cargo <- conflicts[[i]]
          if (length(cargo) && any(visited[cargo] & !visited[paired[cargo]])) next
          partner <- paired[i]
          if (partner && !pick[i] && !visited[partner]) next
          r <- data[[i]]
          service <- .nc_start(max(.nc_end(now,.p_day(travel_time[[loc]][[r$loc]]),v$rests),r$lo),r$duration,v$rests)
          done <- service+r$duration
          qty <- .p_limit(load+r$delta)
          vol <- .p_limit(volume+r$dv)
          if (service>r$hi || done>end || qty<0 || qty>cap || vol<0 || vol>v$vol_cap) next
          cost2 <- .p_limit(cost+.p_dec(distance[[loc]][[r$loc]]))
          route2 <- c(route,ids[i])
          visited2 <- visited
          visited2[i] <- TRUE
          mask2 <- mask+bit[i]
          key <- as.character(mask2)
          if (.nc_end(done,.p_day(travel_time[[r$loc]][[depot]]),v$rests)<=end && all(visited2[paired[which(visited2 & pick)]])) {
            c2 <- .p_limit(cost2+.p_dec(distance[[r$loc]][[depot]]))
            old <- options[[key]]
            if (is.null(old) || c2 < old$cost || (c2==old$cost && .p_path_before(route2,old$route)))
              options[[key]] <<- list(cost=c2,route=route2)
          }
          left <- stores
          for (k in names(use)) left[[k]] <- .c_get(stores,k)-use[[k]]
          extend(r$loc,done,qty,vol,cost2,route2,visited2,mask2,left)
        }
      }
      extend(depot,start,initial,v$vol_open,0,character(),logical(n),0,.p_map(v$stores,.p_dec))
      next_states <- list()
      for (state in names(states)) for (key in names(options)) {
        a <- as.integer(state)
        b <- as.integer(key)
        if (bitwAnd(a,b)!=0L) next
        nextkey <- as.character(bitwOr(a,b))
        old <- next_states[[nextkey]]
        cost <- .p_limit(states[[state]]$cost+options[[key]]$cost)
        routes <- c(states[[state]]$routes,list(options[[key]]$route))
        if (is.null(old) || cost<old$cost || (cost==old$cost && .c_plan_before(routes,old$routes)))
          next_states[[nextkey]] <- list(cost=cost,routes=routes)
      }
      states <- next_states
    }
    answer <- states[[as.character(2^n-1)]]
    if (is.null(answer)) {
      if(!measure) return(list(status="INFEASIBLE",code="ERR_ROUTE_INFEASIBLE"))
      best <- NULL
      for(candidate in states) {
        size <- sum(lengths(candidate$routes))
        if(is.null(best) || size>best$size || (size==best$size && (candidate$cost<best$cost ||
            (candidate$cost==best$cost && .c_plan_before(candidate$routes,best$routes))))) best <- c(candidate,list(size=size))
      }
      missing <- setdiff(ids,unlist(best$routes,use.names=FALSE))
      return(details(list(status="INFEASIBLE",code="ERR_ROUTE_INFEASIBLE",complete=FALSE,unassigned=as.list(missing),
                          partial_routes=stats::setNames(lapply(best$routes,as.list),.p_sort(names(trucks))))))
    }
    details(list(routes=stats::setNames(lapply(answer$routes,as.list),.p_sort(names(trucks))), distance=.p_txt(answer$cost)))
  })
}
