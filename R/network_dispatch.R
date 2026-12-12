# A fixed trip charge is shared by all shipments on one lane and day.
.ds_pair <- function(a,b) paste0(nchar(a,type="bytes"),":",a,b)

.ds_unit <- function(row,unit) {
    for (field in intersect(c("unit","uom"),names(row))) {
        v <- .p_id(row[[field]])
        .p_check(is.null(unit) || identical(unit,v),"ERR_DISPATCH_UNIT")
        unit <- v
    }
    unit
}

.ds_components <- function(links,n) {
    if (!n) return(list())
    parent <- seq_len(n)
    root <- function(k) {
        while (parent[k]!=k) {
            parent[k] <<- parent[parent[k]]
            k <- parent[k]
        }
        k
    }
    for (members in links) if (length(members)>1L) {
        a <- root(members[1L])
        for (i in members[-1L]) parent[root(i)] <- a
    }
    split(seq_len(n),vapply(seq_len(n),root,0L))
}

.ds_normalize <- function(values) {
    # The allocation kernel uses a six-place grid. Coarser, dimensionally
    # equivalent integer rows also support four-decimal mass times four-decimal quantity.
    if (!any(grepl("[.][0-9]{7,}$",values)) && all(abs(as.numeric(values))<2^53/1e6)) return(values)
    q <- lapply(values,.q)
    multiple <- Reduce(function(a,b) .q_int((a/.p_gcd(a,b))*b),
                       vapply(q,function(x) unname(x[2]),0),init=1)
    whole <- vapply(q,function(x) .q_int(x[1]*(multiple/x[2])),0)
    divisor <- Reduce(.p_gcd,abs(whole),init=0)
    if (!divisor) return(rep("0",length(values)))
    vapply(whole/divisor,function(x) sprintf("%.0f",x),"")
}

.ds_allocate <- function(group,candidates,lanes,stock,binding) {
    supply <- orders <- trip_orders <- list()
    real <- integer()
    add <- function(key,tier,margin,need) {
        orders[[key]] <<- list(id=key,tier=tier,mandatory=FALSE,margin=.q_text(margin),
                              requirements=lapply(need,.q_text))
    }
    for (i in group) {
        cnd <- candidates[[i]]
        lane <- lanes[[cnd$lane]]
        key <- sprintf("A%012d",i)
        real[key] <- i
        trip <- cnd$trip
        trip_orders[[trip]] <- c(trip_orders[[trip]],key)
        keys <- c(paste0("S",cnd$ship),paste0("M",trip),paste0("V",trip))
        supply[keys] <- list(.q(1),lane$mass,lane$volume)
        need <- stats::setNames(list(.q(1),cnd$mass,cnd$volume),keys)
        if (cnd$pool %in% binding) {
            pool_key <- paste0("P",cnd$pool)
            supply[[pool_key]] <- stock[[cnd$pool]]$qty
            need[[pool_key]] <- cnd$qty
        }
        add(key,cnd$tier,.q(0),need)
    }
    for (trip in names(trip_orders)) {
        keys <- trip_orders[[trip]]
        charge <- lanes[[candidates[[real[[keys[1L]]]]]$lane]]$cost
        if (!charge[1]) next
        if (length(keys)==1L) {
            orders[[keys]]$margin <- .q_text(.q_plus(.q(0),charge,-1L))
            next
        }
        # The third tier always contains exactly one slack choice per shared
        # paid trip. An unused trip earns its fee, consuming its entire gate.
        gate <- paste0("G",trip)
        label <- paste0("D",trip)
        supply[[gate]] <- .q(length(keys))
        supply[[label]] <- .q(1)
        for (key in keys) orders[[key]]$requirements[[gate]] <- "1"
        add(paste0("Z",trip,"a"),3L,charge,stats::setNames(list(.q(1),.q(length(keys))),c(label,gate)))
        add(paste0("Z",trip,"b"),3L,.q(0),stats::setNames(list(.q(1)),label))
    }
    available <- lapply(supply,.q_text)
    for (resource in names(available)) {
        keys <- names(orders)[vapply(orders,function(r) !is.null(r$requirements[[resource]]),FALSE)]
        vals <- c(available[[resource]],vapply(orders[keys],function(r) r$requirements[[resource]],""))
        scaled <- .ds_normalize(vals)
        available[[resource]] <- unname(scaled[1L])
        for (i in seq_along(keys)) orders[[keys[i]]]$requirements[[resource]] <- unname(scaled[i+1L])
    }
    margins <- .ds_normalize(vapply(orders,function(r) r$margin,""))
    for (i in seq_along(orders)) orders[[i]]$margin <- unname(margins[i])
    chosen <- .wf_value(allocation_optimize(available,unname(orders)))$selected
    unname(real[intersect(unlist(chosen,use.names=FALSE),names(real))])
}

.ds_greedy <- function(rule,ships,candidates,by_ship,stock,lanes,lane_rows) {
    ids <- .p_sort(names(ships))
    ids <- ids[order(vapply(ships[ids],function(r) r$release,0))]
    loads <- list()
    selected <- integer()
    for (id in ids) {
        best <- NULL
        for (i in by_ship[[id]]) {
            row <- candidates[[i]]
            lane <- lanes[[row$lane]]
            load <- loads[[row$trip]]
            if (is.null(load)) load <- list(.q(0),.q(0))
            kg <- .q_plus(load[[1L]],row$mass)
            litres <- .q_plus(load[[2L]],row$volume)
            if (.q_cmp(stock[[row$pool]]$qty,row$qty)<0 || .q_cmp(kg,lane$mass)>0 ||
                .q_cmp(litres,lane$volume)>0) next
            score <- if (rule=="cheapest_lane") lane$cost else .q_nonnegative(lane_rows[[row$lane]]$distance_km)
            # Candidate lanes already follow stable ID order.
            if (is.null(best) || .q_cmp(score,best$score)<0)
                best <- list(i=i,row=row,score=score,load=list(kg,litres))
        }
        if (!is.null(best)) {
            row <- best$row
            stock[[row$pool]]$qty <- .q_plus(stock[[row$pool]]$qty,row$qty,-1L)
            loads[[row$trip]] <- best$load
            selected <- c(selected,best$i)
        }
    }
    sort(selected)
}

.ds_dispatch <- function(w,rule="optimized") {
    .p_check(is.list(w) && all(c("materials","stock","lanes","shipments") %in% names(w)),"ERR_DISPATCH_WORLD")
    .p_check((is.null(w$currency) || identical(w$currency,"EUR")) &&
             (is.null(w$time_unit) || w$time_unit %in% c("day","days")),"ERR_DISPATCH_UNIT")
    for (field in intersect(c("horizon","known_at","valid_at"),names(w))) .p_day(w[[field]])
    for (field in intersect(c("materials","shipments","stock","lanes","warehouses","customer_zones"),names(w)))
        .p_check(!is.null(w[[field]]) && is.list(w[[field]]) && all(vapply(w[[field]],is.list,FALSE)),"ERR_DISPATCH_WORLD")
    if (!is.null(w$quantity_unit)) .p_id(w$quantity_unit)
    material <- .p_named(w$materials)
    ships <- .p_named(w$shipments)
    lane_rows <- .p_named(w$lanes)
    warehouses <- if(!is.null(w$warehouses)) names(.p_named(w$warehouses))
    zones <- if(!is.null(w$customer_zones)) names(.p_named(w$customer_zones))
    units <- lapply(material,function(r) .ds_unit(r,w$quantity_unit))
    measures <- lapply(material,function(r) {
        list(mass=.q_nonnegative(r$mass_kg),volume=.q_nonnegative(r$volume_l))
    })
    stock <- list()
    denied <- character()
    for (r in w$stock) {
        wh <- .p_id(r$warehouse)
        m <- .p_id(r$material)
        .p_check(m %in% names(measures) && (is.null(w$warehouses) || wh %in% warehouses),"ERR_DISPATCH_REFERENCE")
        units[m] <- list(.ds_unit(r,units[[m]]))
        key <- .ds_pair(wh,m)
        .p_check(!key %in% names(stock),"ERR_DUPLICATE_STOCK")
        stock[[key]] <- list(warehouse=wh,material=m,qty=.q_nonnegative(r$qty))
        if (any(c("disposal_right","disposal_right_known_day") %in% names(r))) {
            flag <- r[["disposal_right"]]
            .p_check(is.null(flag) || .ec_bool(flag),"ERR_STOCK_RIGHT")
            if ("disposal_right_known_day" %in% names(r)) {
                .p_check(!is.null(w$known_at),"ERR_KNOWLEDGE_CUTOFF")
                if (.p_day(r$disposal_right_known_day)>.p_day(w$known_at)) flag <- NULL
            }
            stock[[key]]["disposal_right"] <- list(flag)
            if (!isTRUE(flag)) denied <- c(denied,key)
        }
    }
    lanes <- by_zone <- list()
    for (id in .p_sort(names(lane_rows))) {
        r <- lane_rows[[id]]
        .p_check(is.null(r$currency) || identical(r$currency,"EUR"),"ERR_DISPATCH_UNIT")
        wh <- .p_id(r$warehouse)
        zone <- .p_id(r$zone)
        .p_check((is.null(w$warehouses) || wh %in% warehouses) && (is.null(w$customer_zones) || zone %in% zones),
                 "ERR_DISPATCH_REFERENCE")
        lanes[[id]] <- list(warehouse=wh,zone=zone,mass=.q_nonnegative(r$capacity_kg),volume=.q_nonnegative(r$capacity_l),
                            cost=.q_nonnegative(r$cost_eur_per_trip),transit=.p_day(r$transit_days))
        if ("closed_days" %in% names(r)) {
            .p_check(!is.null(r$closed_days) && (is.list(r$closed_days) || is.numeric(r$closed_days)),"ERR_LANE_CALENDAR")
            closed <- vapply(r$closed_days,.p_day,0L)
            .p_check(!anyDuplicated(closed),"ERR_LANE_CALENDAR")
            lanes[[id]]$closed <- closed
        }
        by_zone[[zone]] <- c(by_zone[[zone]],id)
    }
    candidates <- by_ship <- by_trip <- by_pool <- pool_ships <- list()
    for (id in .p_sort(names(ships))) {
        r <- ships[[id]]
        m <- .p_id(r$material)
        zone <- .p_id(r$zone)
        .p_check(m %in% names(measures) && (is.null(w$customer_zones) || zone %in% zones),"ERR_DISPATCH_REFERENCE")
        units[m] <- list(.ds_unit(r,units[[m]]))
        amount <- .q_nonnegative(r$qty)
        .p_check(amount[1]>0,"ERR_SHIPMENT_QUANTITY")
        d <- .p_day(r$release)
        due <- .p_day(r$due)
        departures <- d
        if ("dispatch_days" %in% names(r)) {
            .p_check(!is.null(r$dispatch_days) && (is.list(r$dispatch_days) || is.numeric(r$dispatch_days)),"ERR_DISPATCH_DAYS")
            departures <- sort(vapply(r$dispatch_days,.p_day,0L))
            .p_check(!anyDuplicated(departures) && all(departures>=d),"ERR_DISPATCH_DAYS")
        }
        kg <- .q_mul(amount,measures[[m]]$mass)
        vol <- .q_mul(amount,measures[[m]]$volume)
        for (lk in by_zone[[zone]]) {
            lane <- lanes[[lk]]
            pool <- .ds_pair(lane$warehouse,m)
            if (pool %in% denied || is.null(stock[[pool]]) || .q_cmp(amount,stock[[pool]]$qty)>0 ||
                .q_cmp(kg,lane$mass)>0 || .q_cmp(vol,lane$volume)>0) next
            for (depart in departures) {
                if (depart %in% lane$closed || (!is.null(w$horizon) && depart>w$horizon)) next
                arrival <- as.double(depart)+lane$transit
                tier <- if (!is.null(w$horizon) && arrival>w$horizon) 2L else as.integer(arrival>due)
                trip <- .ds_pair(lk,depart)
                i <- length(candidates)+1L
                candidates[[i]] <- list(ship=id,lane=lk,dispatch_day=depart,pool=pool,trip=trip,qty=amount,mass=kg,volume=vol,
                                        tier=tier,ontime=tier==0L)
                by_ship[[id]] <- c(by_ship[[id]],i)
                by_trip[[trip]] <- c(by_trip[[trip]],i)
                by_pool[[pool]] <- c(by_pool[[pool]],i)
                pool_ships[[pool]][[id]] <- amount
            }
        }
    }
    binding <- names(pool_ships)[vapply(names(pool_ships),function(p)
        .q_cmp(Reduce(.q_plus,pool_ships[[p]],init=.q(0)),stock[[p]]$qty)>0,FALSE)]
    groups <- .ds_components(c(by_ship,by_trip,by_pool[binding]),length(candidates))
    if (rule=="optimized") {
        chosen <- sort(unlist(lapply(groups,.ds_allocate,candidates=candidates,lanes=lanes,stock=stock,binding=binding),
                              use.names=FALSE))
    } else if (rule=="nearest_warehouse" && any(vapply(lane_rows,function(l) is.null(l$distance_km),FALSE))) {
        return(list(status="UNDETERMINED",code="ERR_LANE_DISTANCE_MISSING"))
    } else {
        chosen <- .ds_greedy(rule,ships,candidates,by_ship,stock,lanes,lane_rows)
    }
    assignments <- deliveries <- stats::setNames(list(),character())
    tours <- list()
    on_time <- 0L
    for (i in chosen) {
        cnd <- candidates[[i]]
        id <- cnd$ship
        lane <- lanes[[cnd$lane]]
        .p_check(!id %in% names(assignments),"ERR_SOLUTION_CHECK")
        assignments[[id]] <- cnd$lane
        release <- ships[[id]]$release
        deliveries[[id]] <- list(lane=cnd$lane,warehouse=lane$warehouse,release=release,
                                  arrival=as.double(cnd$dispatch_day)+lane$transit,on_time=cnd$ontime)
        if ("dispatch_days" %in% names(ships[[id]])) deliveries[[id]]$dispatch_day <- cnd$dispatch_day
        on_time <- on_time+as.integer(cnd$ontime)
        tours[[cnd$trip]] <- c(tours[[cnd$trip]],i)
        stock[[cnd$pool]]$qty <- .q_plus(stock[[cnd$pool]]$qty,cnd$qty,-1)
        .p_check(stock[[cnd$pool]]$qty[1]>=0,"ERR_SOLUTION_CHECK")
    }
    trips <- list()
    cost <- .q(0)
    for (members in tours) {
        items <- candidates[members]
        id <- items[[1L]]$lane
        lane <- lanes[[id]]
        kg <- Reduce(.q_plus,lapply(items,function(x) x$mass),init=.q(0))
        vol <- Reduce(.q_plus,lapply(items,function(x) x$volume),init=.q(0))
        .p_check(.q_cmp(kg,lane$mass)<=0 && .q_cmp(vol,lane$volume)<=0,"ERR_SOLUTION_CHECK")
        cost <- .q_plus(cost,lane$cost)
        trips[[length(trips)+1L]] <- list(lane=id,release=items[[1L]]$dispatch_day,
                                          shipments=lapply(items,function(x) x$ship),mass_kg=.q_text(kg),
                                          volume_l=.q_text(vol),cost_eur=.q_text(lane$cost))
    }
    if (length(trips)) trips <- trips[order(vapply(trips,function(x) x$lane,""),vapply(trips,function(x) x$release,0),
                                           method="radix")]
    remaining <- unname(lapply(stock,function(r) {r$qty <- .q_text(r$qty);r}))
    if(length(remaining)) remaining <- remaining[order(vapply(remaining,function(x) x$warehouse,""),
                                        vapply(remaining,function(x) x$material,""),method="radix")]
    transit <- vapply(candidates[chosen],function(r) r$tier==2L,FALSE)
    result <- list(delivered_shipments=length(chosen)-sum(transit),on_time=on_time,transport_cost=.q_text(cost),
         assignments=assignments,deliveries=deliveries,trips=trips,
         unassigned_shipments=as.list(.p_sort(setdiff(names(ships),names(assignments)))),
         remaining_stock=remaining,component_count=length(groups),
         max_component_candidates=if(length(groups)) max(lengths(groups)) else 0L,
         stock_constraints_retained=length(binding))
    if (!is.null(w$horizon)) result$in_transit_shipments <- as.list(.p_sort(names(assignments)[transit]))
    result
}
