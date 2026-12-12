# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.lr_ids <- function(x, allowed) {
  ids <- vapply(x, .p_id, "")
  .p_check(!anyDuplicated(ids) && all(ids %in% allowed))
  ids
}

.lr_calendar <- function(x, n) {
  .p_check(length(x) == n && (is.list(x) || is.numeric(x)) && is.null(names(x)))
  as.double(vapply(x, .p_day, 1L))
}

.lr_gate <- function(x) {
  if (is.null(x)) return(NA)
  .p_check(is.logical(x) && length(x) == 1L && !is.na(x))
  x
}

.lr_network <- function(world, event) {
  .p_check(is.list(world$resources) && length(world$resources) > 0L)
  h <- length(world$resources[[1L]])
  .p_check(h > 0L)
  resources <- .p_map(world$resources, function(x) .lr_calendar(x, h))
  lanes <- lapply(.p_named(world$lanes), function(row) {
    nodes <- .lr_ids(row$resources, names(resources))
    .p_check(length(nodes) > 0L)
    list(nodes=nodes, capacity=.lr_calendar(row$capacity, h), lead=as.double(.p_day(row$lead_time)))
  })
  orders <- lapply(.p_named(world$orders), function(row) {
    routes <- .lr_ids(row$lanes, names(lanes))
    qty <- .p_day(row$qty)
    .p_check(qty > 0L && length(routes) > 0L)
    travel <- vapply(lanes[routes], "[[", 0.0, "lead")
    list(qty=qty, release=.p_day(row$release_day), due=.p_day(row$due_day),
         routes=routes[order(travel, routes, method="radix")],
         accept=.lr_gate(row$partial_acceptance),
         late=.p_dec(row$late_unit_day_cost), unmet=.p_dec(row$unmet_unit_cost))
  })
  due <- vapply(orders, "[[", 1L, "due")
  priority <- if (length(orders)) names(orders)[order(due,names(orders),method="radix")] else character()
  affected <- .p_id(event$resource)
  .p_check(affected %in% names(resources))
  start <- .p_day(event$start_day)
  knowledge <- if (is.null(event$known_day)) start else .p_day(event$known_day)
  fractions <- vapply(event$available_fraction, .p_dec, 0.0)
  .p_check(length(fractions) > 0L && all(fractions <= 1e6))
  list(h=h, resources=resources, lanes=lanes, orders=orders, priority=priority,
       affected=affected, start=start, action_start=max(start,knowledge), fractions=fractions,
       known=is.null(world$known_at) || .p_day(world$known_at) >= knowledge)
}

.lr_option <- function(row, n) {
  splits <- .lr_ids(row$split_orders, names(n$orders))
  .p_check("qualified" %in% names(row))
  gates <- c(.lr_gate(row$qualified), vapply(n$orders[splits], "[[", TRUE, "accept"))
  extra <- function(calendars, allowed) {
    .p_check(all(names(calendars) %in% allowed))
    .p_map(calendars, function(x) {
      v <- .lr_calendar(x, n$h)
      .p_check(all(v[seq_len(min(n$action_start, n$h))] == 0))
      v
    })
  }
  list(id=row$id, cost=.p_dec(row$cost), splits=splits, gates=gates,
       group=if (!is.null(row$exclusive_group)) .p_id(row$exclusive_group),
       extra=extra(row$extra_capacity, names(n$resources)),
       lane_extra=extra(row$extra_lane_capacity, names(n$lanes)))
}

.lr_replay <- function(n, disrupted, actions=list()) {
  slots <- n$resources
  lane_slots <- lapply(n$lanes, "[[", "capacity")
  if (disrupted && n$known) {
    for (j in seq_along(n$fractions)) {
      i <- as.double(n$start) + j
      if (i > n$h) break
      slots[[n$affected]][i] <- .p_limit(slots[[n$affected]][i] * n$fractions[j]) %/% 1e6
    }
  }
  splits <- character()
  for (option in actions) {
    splits <- union(splits, option$splits)
    for (k in names(option$extra)) slots[[k]] <- .p_limit(slots[[k]] + option$extra[[k]])
    for (k in names(option$lane_extra)) lane_slots[[k]] <- .p_limit(lane_slots[[k]] + option$lane_extra[[k]])
  }
  used <- lapply(slots, function(x) numeric(n$h))
  lane_used <- lapply(lane_slots, function(x) numeric(n$h))
  rows <- lapply(n$orders, function(o) list(delivered=0L, on_time=0L, unmet=o$qty, finish_day=NULL))
  arrivals <- stats::setNames(numeric(length(rows)), names(rows))
  shipments <- list()
  penalty <- 0
  for (i in seq_len(n$h)) {
    t <- i - 1L
    for (k in n$priority) {
      o <- n$orders[[k]]
      if (o$release > t || rows[[k]]$unmet == 0) next
      partial <- k %in% splits && t >= n$action_start
      for (lane in o$routes) {
        route <- n$lanes[[lane]]
        arrival <- t + route$lead
        if (arrival >= n$h) break
        room <- min(lane_slots[[lane]][i] - lane_used[[lane]][i],
                    vapply(route$nodes, function(id) slots[[id]][i]-used[[id]][i], 0.0))
        qty <- min(rows[[k]]$unmet, room)
        if (qty == 0 || (!partial && qty < rows[[k]]$unmet)) next
        for (id in route$nodes) used[[id]][i] <- used[[id]][i] + qty
        lane_used[[lane]][i] <- lane_used[[lane]][i] + qty
        rows[[k]]$unmet <- rows[[k]]$unmet - qty
        rows[[k]]$delivered <- rows[[k]]$delivered + qty
        if (arrival <= o$due) {
          rows[[k]]$on_time <- rows[[k]]$on_time + qty
        } else {
          penalty <- .p_limit(penalty + (arrival-o$due)*qty*o$late)
        }
        shipments[[length(shipments)+1L]] <- list(order=k,lane=lane,day=t,arrival_day=arrival,qty=qty)
        arrivals[k] <- max(arrivals[k],arrival)
        if (rows[[k]]$unmet == 0) break
      }
    }
  }
  for (k in names(rows)) {
    if (rows[[k]]$unmet > 0) {
      penalty <- .p_limit(penalty + rows[[k]]$unmet*n$orders[[k]]$unmet)
    } else rows[[k]]$finish_day <- unname(arrivals[k])
  }
  list(resource_capacity=lapply(slots, as.list), resource_used=lapply(used, as.list),
       lane_used=lapply(lane_used, as.list), shipments=shipments, orders=rows, penalty=.p_txt(penalty))
}

.lr_impact <- function(world, disruption) {
  n <- .lr_network(world, disruption)
  base <- .lr_replay(n, FALSE)
  after <- .lr_replay(n, TRUE)
  list(baseline=base, disrupted=after, penalty_increase=.p_txt(.p_dec(after$penalty)-.p_dec(base$penalty)))
}

.lr_recover <- function(world) {
  n <- .lr_network(world, world$disruption)
  options <- lapply(.p_named(world$options), .lr_option, n=n)
  ids <- .p_sort(names(options))
  .p_check(length(options) <= 16L, "ERR_NETWORK_OPTION_LIMIT")
  alternatives <- list()
  audit <- if(is.null(world$audit_alternatives)) FALSE else world$audit_alternatives
  .p_check(.ec_bool(audit))
  best <- Inf
  for (size in 0:length(options)) {
    sets <- if (!size) list(character()) else utils::combn(ids, size, simplify=FALSE)
    for (chosen in sets) {
      actions <- options[chosen]
      cost <- .p_limit(sum(vapply(actions, "[[", 0.0, "cost")))
      groups <- unlist(lapply(actions, "[[", "group"), use.names=FALSE)
      gates <- unlist(lapply(actions, "[[", "gates"), use.names=FALSE)
      status <- if (anyDuplicated(groups) || FALSE %in% gates) "INELIGIBLE" else if (
        anyNA(gates) || (length(chosen) > 0L && !n$known)) "UNDETERMINED" else "OK"
      row <- list(actions=as.list(chosen),status=status,cost=.p_txt(cost),penalty=NULL,total_cost=NULL)
      if (status == "OK") {
        plan <- .lr_replay(n, TRUE, actions)
        total <- .p_limit(cost + .p_dec(plan$penalty))
        if (audit) {
          plan$lane_capacity <- lapply(names(n$lanes),function(k) {
            cap <- n$lanes[[k]]$capacity
            for(opt in actions) if(k %in% names(opt$lane_extra)) cap <- cap+opt$lane_extra[[k]]
            as.list(cap)
          }); names(plan$lane_capacity) <- names(n$lanes)
          penalties <- lapply(names(n$orders),function(k) plan$orders[[k]]$unmet*n$orders[[k]]$unmet)
          names(penalties) <- names(n$orders)
          for (sh in plan$shipments) {
            k <- sh$order
            penalties[[k]] <- penalties[[k]]+sh$qty*n$orders[[k]]$late*max(0,sh$arrival_day-n$orders[[k]]$due)
          }
          plan$order_penalty <- lapply(penalties,.p_txt)
          row$plan <- plan
        }
        row$penalty <- plan$penalty
        row$total_cost <- .p_txt(total)
        if (total < best) {
          best <- total
          best_actions <- chosen
          best_plan <- plan
        }
      }
      alternatives[[length(alternatives)+1L]] <- row
    }
  }
  list(best_actions=as.list(best_actions), improvement=.p_txt(.p_dec(alternatives[[1L]]$total_cost)-best),
       alternatives=alternatives, plan=best_plan)
}
