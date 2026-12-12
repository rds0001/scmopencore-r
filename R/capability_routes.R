# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_insert_routes <- function(ids,data,trucks,eligible,materials,paired,pick,travel_time,distance,conflicts) {
  groups <- lapply(which(pick | paired==0L),function(i) if(pick[i]) c(i,paired[i]) else i)
  by_group <- function(field) vapply(groups,function(g) min(vapply(data[g],"[[",0,field)),0)
  first <- vapply(groups,"[[",0L,1L)
  groups <- groups[order(by_group("hi"),by_group("lo"),first,method="radix")]
  fleet <- .p_sort(names(trucks))
  routes <- stats::setNames(lapply(fleet,function(k) integer()),fleet)
  costs <- stats::setNames(numeric(length(fleet)),fleet)
  fleet_data <- lapply(trucks,function(v) {
    t <- list(depot=.p_id(v$depot),start=.p_day(v$shift_start),end=.p_day(v$shift_end),
              opening=.p_dec(v$initial_load),capacity=.p_dec(v$capacity),stores=.p_map(v$stores,.p_dec))
    .p_check(t$start<=t$end && t$opening<=t$capacity)
    t
  })
  locations <- .p_sort(unique(c(vapply(data,"[[","","loc"),vapply(fleet_data,"[[","","depot"))))
  travel <- km <- matrix(NA_real_,length(locations),length(locations))
  # Sparse transport matrices are accepted. Only a queried unavailable arc fails.
  for (i in seq_along(locations)) {
    origin <- locations[i]
    for (dst in intersect(locations,names(travel_time[[origin]])))
      travel[i,match(dst,locations)] <- .p_day(travel_time[[origin]][[dst]])
    for (dst in intersect(locations,names(distance[[origin]])))
      km[i,match(dst,locations)] <- .p_dec(distance[[origin]][[dst]])
  }
  site <- match(vapply(data,"[[","","loc"),locations)
  earliest <- vapply(data,"[[",0,"lo")
  latest <- vapply(data,"[[",0,"hi")
  duration <- vapply(data,"[[",0,"duration")
  delta <- vapply(data,"[[",0,"delta")
  replay <- function(id,route) {
    t <- fleet_data[[id]]
    depot <- match(t$depot,locations)
    trail <- c(depot,site[route],depot)
    arcs <- cbind(trail[-length(trail)],trail[-1L])
    time <- travel[arcs]
    length_km <- km[arcs]
    .p_check(!anyNA(time) && !anyNA(length_km))
    loads <- t$opening+cumsum(delta[route])
    volume <- trucks[[id]]$vol_open+cumsum(vapply(data[route],"[[",0,"dv"))
    if (any(loads<0 | loads>t$capacity) || any(volume<0 | volume>trucks[[id]]$vol_cap)) return(Inf)
    onboard <- logical(length(ids))
    finish <- t$start
    for (j in seq_along(route)) {
      i <- route[j]
      if (pick[i]) {
        if (any(onboard[conflicts[[i]]])) return(Inf)
        onboard[i] <- TRUE
      } else if (paired[i]>0) onboard[paired[i]] <- FALSE
      start <- .nc_start(max(.nc_end(finish,time[j],trucks[[id]]$rests),earliest[i]),duration[i],trucks[[id]]$rests)
      if (start>latest[i]) return(Inf)
      finish <- start+duration[i]
    }
    if (.nc_end(finish,time[length(time)],trucks[[id]]$rests)>t$end) Inf else .p_limit(sum(length_km))
  }
  for (g in groups) {
    best <- NULL
    best_delta <- Inf
    for (truck in fleet) {
      route <- routes[[truck]]
      if (!all(vapply(g,function(i) truck %in% eligible[[i]],TRUE))) next
      stores <- fleet_data[[truck]]$stores
      valid <- TRUE
      for (i in c(route,g)) for (material in names(materials[[i]])) {
        stores[[material]] <- .c_get(stores,material)-materials[[i]][[material]]
        if (stores[[material]]<0) valid <- FALSE
      }
      if (!valid) next
      n <- length(route)
      for (a in 0:n) for (b in if(length(g)==2L) a:n else a) {
        candidate <- route
        if (length(g)==2L) candidate <- append(candidate,g[2L],after=b)
        candidate <- append(candidate,g[1L],after=a)
        cost <- replay(truck,candidate)
        if (!is.finite(cost)) next
        increase <- cost-costs[[truck]]
        if (increase<best_delta || (increase==best_delta && identical(truck,best$truck) &&
                                    .p_path_before(ids[candidate],ids[best$route]))) {
          best_delta <- increase
          best <- list(truck=truck,route=candidate,cost=cost)
        }
      }
    }
    if (is.null(best)) return(list(status="NOT_SOLVED",code="ERR_ROUTE_HEURISTIC_STALLED",
         unassigned=as.list(ids[setdiff(seq_along(ids),unlist(routes,use.names=FALSE))]),complete=FALSE,partial_routes=lapply(routes,function(r) as.list(ids[r])),
         optimal=FALSE, algorithm="feasible_insertion"))
    routes[[best$truck]] <- best$route
    costs[best$truck] <- best$cost
  }
  for (id in fleet) if(length(routes[[id]])) .p_check(replay(id,routes[[id]])==costs[id],"ERR_SOLUTION_CHECK")
  list(routes=lapply(routes,function(r) as.list(ids[r])), distance=.p_txt(.p_limit(sum(costs))),
       optimal=FALSE, algorithm="feasible_insertion")
}
