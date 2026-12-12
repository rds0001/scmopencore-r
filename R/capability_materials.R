# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_vec <- function(x, n = NULL, scalar = FALSE, parse = .p_dec) {
  .p_check(is.atomic(x) || is.list(x))
  value <- unname(vapply(x, parse, numeric(1)))
  if (!is.null(n)) {
    if (scalar && length(value) == 1L) value <- rep(value, n)
    .p_check(length(value) == n, "ERR_LENGTH_MISMATCH")
  }
  value
}

.c_texts <- function(x) as.list(unname(vapply(x, .p_txt, "")))

bom_select_configuration <- function(candidates=NULL, facts=NULL, as_of=NULL, qualification_detail=FALSE, engineering=NULL) {
  inp <- as.list(environment())
  .p_seed("bom.select_configuration", inp, function() {
    facts <- .mb_value(facts,list())
    if(!is.null(engineering)) return(.cf_evaluate(candidates,facts,as_of,engineering))
    day <- .p_day(as_of)
    .p_check(is.list(facts))
    .p_check(.ec_bool(qualification_detail))
    qualifications <- stats::setNames(list(),character())
    rows <- .p_named(candidates)
    eligible <- blocked <- undetermined <- character()
    best <- NULL
    bestcost <- Inf
    for (id in .p_sort(names(rows))) {
      row <- rows[[id]]
      components <- .p_map(row$components, .p_dec)
      .p_check(length(components) > 0L && all(unlist(components) > 0))
      start <- .p_day(row$valid_from)
      stop <- if (is.null(row$valid_to)) Inf else .p_day(row$valid_to)
      .p_check(start < stop)
      required <- vapply(row$requires, .p_id, "")
      known <- vapply(required, function(k) {
        f <- facts[[k]]
        if (is.null(f)) return(NA)
        .p_check(is.logical(f) && length(f) == 1L)
        f
      }, TRUE)
      cost <- .p_dec(row$additional_cost)
      checks <- .cf_bill(row)
      incomplete <- any(lengths(checks)>0)
      if (incomplete || day < start || day >= stop || any(!known, na.rm = TRUE)) {
        blocked <- c(blocked, id)
      } else if (anyNA(known)) {
        undetermined <- c(undetermined, id)
      } else {
        eligible <- c(eligible, id)
        if (cost < bestcost) { best <- id; bestcost <- cost }
      }
      if (qualification_detail) qualifications[[id]] <- list(
        status=if(id %in% blocked) "BLOCK" else if(id %in% undetermined) "REVIEW" else "ELIGIBLE",
        missing=as.list(.p_sort(unique(required[is.na(known)]))),
        failed=as.list(.p_sort(unique(required[!is.na(known) & !known]))))
      if(qualification_detail && incomplete) qualifications[[id]] <- c(qualifications[[id]],checks)
    }
    result <- list(eligible = as.list(eligible), blocked = as.list(blocked),
         undetermined = as.list(undetermined), best = best)
    if (qualification_detail) result$qualifications <- qualifications
    result
  })
}

.c_get <- function(x, key) {
  value <- x[[key]]
  if (is.null(value)) 0 else value
}

.c_positive_map <- function(x) {
  y <- Filter(function(v) v > 0, x)
  stats::setNames(lapply(y[.p_sort(names(y))], .p_txt), .p_sort(names(y)))
}

bom_change_impact <- function(old_requirements, new_requirements, available, reuse_rules, execution=NULL) {
  inp <- as.list(environment())
  .p_seed("bom.change_impact", inp, function() {
    old <- .p_map(old_requirements, .p_dec)
    new <- .p_map(new_requirements, .p_dec)
    supply <- .p_map(available, .p_dec)
    delta <- stats::setNames(list(), character())
    for (id in union(names(old), names(new))) delta[[id]] <- .c_get(new, id) - .c_get(old, id)
    if (!is.null(execution)) {
      rules <- .p_effective(reuse_rules,execution$as_of,execution$as_of)
      planned <- .ec_execution(old,new,supply,rules,execution)
      if (!is.null(planned$status)) return(planned)
      return(c(planned,list(added=.c_positive_map(delta),removed=.c_positive_map(lapply(delta,`-`)))))
    }
    remaining <- new
    used <- list()
    for (id in names(new)) {
      direct <- min(new[[id]], .c_get(supply, id))
      used[[id]] <- direct
      supply[[id]] <- .c_get(supply, id) - direct
      remaining[[id]] <- new[[id]] - direct
    }
    for (rule in reuse_rules) {
      source <- .p_id(rule$source)
      target <- .p_id(rule$target)
      factor <- .p_dec(rule$factor)
      .p_check(factor > 0)
      .p_check(is.null(rule$qualified) || is.logical(rule$qualified))
      if (!isTRUE(rule$qualified)) next
      supply_qty <- .c_get(supply, source)
      need <- .c_get(remaining, target)
      maximum <- .p_ratio(supply_qty, factor, 1e6)
      take <- min(need, maximum)
      if (take == 0) next
      source_qty <- .p_ratio(take, 1e6, factor)
      used[[target]] <- .p_limit(.c_get(used, target) + take)
      remaining[[target]] <- need - take
      supply[[source]] <- supply_qty - source_qty
    }
    list(added = .c_positive_map(delta), removed = .c_positive_map(lapply(delta, `-`)),
         reused = .c_positive_map(used), to_procure = .c_positive_map(remaining),
         surplus = .c_positive_map(supply))
  })
}

bom_pegging <- function(demands, supplies, fixed_links=NULL) {
  inp <- as.list(environment())
  .p_seed("bom.pegging", inp, function() {
    parse <- function(rows) {
      data <- .p_named(rows)
      data <- lapply(data, function(r) list(id = r$id, material = .p_id(r$material),
        qty = .p_dec(r$qty), day = .p_day(r$day), revision = r$revision, owner=r$owner, location=r$location,
        blocked=if(is.null(r$blocked)) 0 else .p_dec(r$blocked),
        withdrawable=if("withdrawable" %in% names(r)) r$withdrawable else TRUE, qualified =
          if ("qualified" %in% names(r)) r$qualified else TRUE))
      data[order(vapply(data, "[[", 0L, "day"), names(data), method = "radix")]
    }
    requirements <- parse(demands)
    stock <- parse(supplies)
    paths <- list()
    if (any(vapply(demands,function(r) "parent_id" %in% names(r),TRUE))) {
      predecessors <- lapply(.p_named(demands),function(r) {
        if (is.null(r$parent_id)) return(character())
        parent <- .p_id(r$parent_id)
        .p_check(parent %in% names(requirements),"ERR_PEG_REFERENCE")
        parent
      })
      for (k in .p_topology(predecessors,"ERR_PEG_CAUSE_CYCLE")) {
        p <- predecessors[[k]]
        paths[[k]] <- as.list(c(if(length(p)) unlist(paths[[p]],use.names=FALSE),k))
      }
    }
    remaining <- lapply(stock,function(s) {
      .p_check(s$blocked<=s$qty,"ERR_STOCK_BALANCE")
      s$qty-s$blocked
    })
    unmet <- lapply(requirements, "[[", "qty")
    eligibility <- function(d,s) {
      if(s$day>d$day || s$material!=d$material || !identical(s$revision,d$revision) ||
         (!is.null(d$owner) && !identical(s$owner,d$owner)) ||
         (!is.null(d$location) && !identical(s$location,d$location))) return("incompatible")
      .p_check(is.null(s$qualified) || identical(s$qualified,TRUE) || identical(s$qualified,FALSE))
      .p_check(is.null(s$withdrawable) || .ec_bool(s$withdrawable))
      if(identical(s$withdrawable,FALSE) || identical(s$qualified,FALSE)) "incompatible"
      else if(is.null(s$withdrawable) || is.null(s$qualified)) "unknown" else "eligible"
    }
    links <- list()
    if (!is.null(fixed_links)) {
      fixed <- .p_named(fixed_links)
      blocked <- pending <- character()
      used_supply <- used_demand <- list()
      for (id in .p_sort(names(fixed))) {
        r <- fixed[[id]]
        sk <- .p_id(r$supply_id)
        dk <- .p_id(r$demand_id)
        .p_check(sk %in% names(stock) && dk %in% names(requirements),"ERR_PEG_REFERENCE")
        q <- .p_dec(r$qty)
        .p_check(q>0,"ERR_PEG_QUANTITY")
        verdict <- eligibility(requirements[[dk]],stock[[sk]])
        if(verdict=="incompatible") blocked <- c(blocked,id)
        if(verdict=="unknown") pending <- c(pending,id)
        used_supply[[sk]] <- .p_limit(.c_get(used_supply,sk)+q)
        used_demand[[dk]] <- .p_limit(.c_get(used_demand,dk)+q)
        links[[length(links)+1L]] <- list(binding_id=id,kind="fixed",demand_id=dk,supply_id=sk,qty=.p_txt(q))
      }
      over_supply <- .p_sort(names(used_supply)[vapply(names(used_supply),function(k) used_supply[[k]]>remaining[[k]],TRUE)])
      over_demand <- .p_sort(names(used_demand)[vapply(names(used_demand),function(k) used_demand[[k]]>unmet[[k]],TRUE)])
      hard <- length(c(blocked,over_supply,over_demand))>0L
      if (hard || length(pending)) return(list(status=if(hard) "INFEASIBLE" else "CONDITIONAL",
          code=if(hard) "ERR_FIXED_PEG" else "ERR_PEG_QUALIFICATION",incompatible_bindings=as.list(blocked),
          unqualified_bindings=as.list(pending),overdrawn_supply=as.list(over_supply),overdrawn_demand=as.list(over_demand)))
      for (k in names(used_supply)) remaining[[k]] <- remaining[[k]]-used_supply[[k]]
      for (k in names(used_demand)) unmet[[k]] <- unmet[[k]]-used_demand[[k]]
    }
    for (d in requirements) {
      for (s in stock) {
        if (eligibility(d,s)!="eligible") next
        use <- min(unmet[[d$id]], remaining[[s$id]])
        if (!use) next
        remaining[[s$id]] <- remaining[[s$id]] - use
        unmet[[d$id]] <- unmet[[d$id]] - use
        row <- list(supply_id=s$id,demand_id=d$id,qty=.p_txt(use))
        if(!is.null(fixed_links)) row$kind <- "planned"
        links[[length(links)+1L]] <- row
      }
    }
    blocked <- lapply(stock,"[[","blocked")
    out <- list(links = links, unmet = lapply(unmet, .p_txt), remaining = Map(function(x,y) .p_txt(x+y),remaining,blocked))
    if(any(unlist(blocked)>0)) out$blocked_qty <- lapply(blocked,.p_txt)
    if (length(paths)) out$demand_paths <- paths
    out
  })
}

planning_mrp <- function(demand, scheduled_receipts, initial_stock, lead_time,
                         minimum_lot = "0", lot_multiple = "1", safety_stock = "0",
                         working_days = NULL, edges = NULL,known_at=NULL,firm_orders=NULL,freeze_through_day=NULL,require_bom_coverage=NULL) {
  inp <- as.list(environment())
  .p_seed("planning.mrp", inp, function() {
    if (!is.null(edges)) {
      edges <- .p_components(edges)
      inp$edges <- edges
    }
    dated <- any(vapply(edges,function(e) any(c("valid_from","valid_to","known_from","known_to","revision") %in% names(e)),TRUE))
    if (dated || !is.null(require_bom_coverage) || !is.null(known_at) || !is.null(firm_orders) || !is.null(freeze_through_day)) return(do.call(.dm_mrp,inp))
    if (!is.null(edges)) {
      ids <- .p_sort(names(demand))
      .p_check(length(ids)>0L && setequal(ids,names(scheduled_receipts)) &&
                 setequal(ids,names(initial_stock)) && setequal(ids,names(lead_time)))
      n <- length(demand[[1L]])
      gross <- .p_map(demand,function(v) .c_vec(v,n))
      .p_check(!any(vapply(edges,function(e) any(c("valid_from","known_from","valid_to","known_to") %in% names(e)),TRUE)))
      graph <- .p_edges(edges)
      .p_check(all(graph$order %in% ids))
      setting <- function(x,id) if (!is.null(names(x))) x[[id]] else x
      plans <- list()
      late <- list()
      for (id in unique(c(graph$order,ids))) {
        fit <- planning_mrp(.c_texts(gross[[id]]),scheduled_receipts[[id]],initial_stock[[id]],lead_time[[id]],
                            setting(minimum_lot,id),setting(lot_multiple,id),setting(safety_stock,id),working_days)
        .p_check(fit$status=="OK",fit$value$code)
        plans[[id]] <- fit$value
        for (edge in Filter(function(e) e$parent==id,graph$edges)) {
          factor <- function(x) {
            q <- .p_ratio(.p_dec(x),edge$coefficient,1e6)
            if (edge$mode=="loss") .p_ratio(q,1e6,1e6-edge$scrap) else .p_ratio(q,1e6+edge$scrap,1e6)
          }
          to <- edge$child
          gross[[to]] <- .p_limit(gross[[to]]+vapply(fit$value$planned_releases,factor,0))
          for (exc in fit$value$past_due) {
            q <- factor(exc$qty)
            late[[length(late)+1L]] <- list(parent=id,material=to,qty=.p_txt(q),parent_receipt_day=exc$receipt_day)
            gross[[to]][1L] <- .p_limit(gross[[to]][1L]+q)
          }
        }
      }
      return(list(items=plans,past_due_component_requirements=late))
    }
    gross <- .c_vec(demand)
    n <- length(gross)
    .p_check(n > 0L)
    arrivals <- .c_vec(scheduled_receipts, n)
    stock <- .p_dec(initial_stock)
    lead <- .p_day(lead_time)
    minlot <- .p_dec(minimum_lot)
    grid <- .p_dec(lot_multiple)
    safety <- .p_dec(safety_stock)
    .p_check(grid > 0)
    days <- if (is.null(working_days)) seq_len(n) - 1L else .c_vec(working_days, n, parse = .p_day)
    .p_check(!is.unsorted(days, strictly = TRUE))
    net <- receipts <- ending <- releases <- numeric(n)
    past <- list()
    for (i in seq_len(n)) {
      stock <- .p_limit(stock + arrivals[i] - gross[i])
      net[i] <- max(0, .p_limit(safety - stock))
      if (net[i] > 0) {
        need <- max(net[i], minlot)
        receipts[i] <- .p_limit((need %/% grid + (need %% grid != 0)) * grid)
        stock <- .p_limit(stock + receipts[i])
        if (i <= lead) {
          past[[length(past) + 1L]] <- list(receipt_day = days[i], qty = .p_txt(receipts[i]), lead_time = lead)
        } else releases[i - lead] <- receipts[i]
      }
      ending[i] <- stock
    }
    list(gross_requirements = .c_texts(gross), net_requirements = .c_texts(net),
         planned_receipts = .c_texts(receipts), ending_inventory = .c_texts(ending),
         planned_releases = .c_texts(releases), past_due = past)
  }, limits = "Finite production resource capacity is not assessed.")
}

planning_wagner_whitin <- function(demand, setup_cost, holding_cost, initial_stock = "0", capacity = NULL,
                                   unit_costs=NULL,terminal_policy=NULL) {
  inp <- as.list(environment())
  .p_seed("planning.wagner_whitin", inp, function() {
    .p_check(is.null(capacity),"ERR_CAPACITATED_MODEL_REQUIRED")
    gross <- .c_vec(demand)
    n <- length(gross)
    .p_check(n > 0L)
    prices <- .c_vec(if(is.null(unit_costs)) 0 else unit_costs,n,TRUE)
    setup <- .c_vec(setup_cost, n, TRUE)
    holding <- .c_vec(holding_cost, n, TRUE)
    opening <- .p_dec(initial_stock)
    net <- gross
    initial <- opening
    for (i in seq_len(n)) {
      covered <- min(initial, gross[i])
      net[i] <- net[i] - covered
      initial <- initial - covered
    }
    if(!is.null(terminal_policy)) {
      .p_check(is.list(terminal_policy) && setequal(names(terminal_policy),c("kind","qty")) &&
               terminal_policy$kind %in% c("exact","minimum"),"ERR_TERMINAL_POLICY")
      target <- .p_dec(terminal_policy$qty)
      if(terminal_policy$kind=="exact" && initial>target)
        return(list(status="INFEASIBLE",code="ERR_TERMINAL_EXCESS"))
      net[n] <- .p_limit(net[n]+max(0,target-initial))
    }
    # Column j is the final order date. At t extend j's lot to cover net[t].
    dp <- c(0, rep(Inf, n))
    previous <- integer(n)
    cost <- numeric(n)
    cumulative_hold <- c(0, .p_limit(cumsum(holding)))
    for (t in seq_len(n)) {
      for (j in seq_len(t)) {
        if (t == j) cost[j] <- dp[j] + setup[j]
        carry <- cumulative_hold[t] - cumulative_hold[j]
        cost[j] <- .p_limit(cost[j] + .p_ratio(net[t], .p_limit(carry+prices[j]), 1e6))
      }
      if (net[t] == 0) {
        dp[t + 1L] <- dp[t]
        previous[t] <- t
      } else {
        previous[t] <- which.min(cost[seq_len(t)])
        dp[t + 1L] <- cost[previous[t]]
      }
    }
    orders <- numeric(n)
    t <- n
    while (t > 0L) {
      j <- previous[t]
      orders[j] <- .p_limit(sum(net[j:t]))
      t <- j - 1L
    }
    ending <- .p_limit(opening + cumsum(orders - gross))
    fixed <- .p_limit(sum(setup[orders > 0]))
    carry <- .p_limit(sum(mapply(.p_ratio, ending, holding, MoreArgs = list(divisor = 1e6))))
    purchase <- .p_limit(sum(mapply(.p_ratio,orders,prices,MoreArgs=list(divisor=1e6))))
    out <- list(orders = .c_texts(orders), ending_inventory = .c_texts(ending),
         setup_cost = .p_txt(fixed), holding_cost = .p_txt(carry), total_cost = .p_txt(.p_limit(fixed + carry + purchase)))
    if(!is.null(unit_costs) || !is.null(terminal_policy)) out$purchase_cost <- .p_txt(purchase)
    out
  })
}

planning_capacitated_lot <- function(demand, capacity, setup_cost, unit_cost,
                                     holding_cost, initial_stock = 0L, terminal_stock = 0L,
                                     lot_multiple = 1L, minimum_lot = 1L, unit_load = 1L,
                                     setup_load = 0L, available_qty = NULL, fixed_production = NULL,
                                     scenarios = NULL, information_sets = NULL,
                                     setup_families = NULL, family_setup_cost = 0, family_setup_load = 0L,
                                     component_requirements = NULL, material_receipts = NULL,bound_details=FALSE,search=NULL,outsourcing=NULL,overtime=NULL,backlog=NULL) {
  inp <- as.list(environment())
  .p_seed("planning.capacitated_lot", inp, function() {
    .p_check(is.logical(bound_details) && length(bound_details)==1L && !is.na(bound_details))
    .p_check(!is.null(capacity) && !any(vapply(capacity,is.null,TRUE)),"ERR_UNPROVEN_LOT_BOUND")
    budget <- if (!is.null(search)) .c_lot_budget(search)
    inp$search <- NULL
    flexible <- !is.null(outsourcing)||!is.null(overtime)||!is.null(backlog)
    if(flexible && is.null(names(demand))) {
      inp$demand <- list(item=demand)
      inp$capacity <- as.list(.c_vec(capacity,length(demand),TRUE,.p_day))
      out <- .c_solve_lots(inp,budget)
      if(!is.null(out$production)) for(k in c("production","ending_inventory","ending_backlog","outsourced_orders","outsourced_receipts"))
        out[[k]] <- out[[k]]$item
      return(out)
    }
    if (!is.null(names(demand))) return(.c_solve_lots(inp,budget))
    .p_check(is.null(scenarios) && is.null(information_sets) && is.null(setup_families) &&
               is.null(component_requirements) && is.null(material_receipts) &&
               length(family_setup_cost)==1L && length(family_setup_load)==1L &&
               .p_dec(family_setup_cost)==0 && .p_day(family_setup_load)==0,"ERR_LOT_PROFILE")
    .p_check(identical(as.numeric(c(lot_multiple,minimum_lot,unit_load,setup_load)),c(1,1,1,0)) &&
               is.null(available_qty) && is.null(fixed_production),"ERR_LOT_PROFILE")
    gross <- .c_vec(demand, parse = .p_day)
    n <- length(gross)
    .p_check(n > 0L)
    cap <- .c_vec(capacity, n, TRUE, .p_day)
    fixed <- .c_vec(setup_cost, n, TRUE)
    variable <- .c_vec(unit_cost, n, TRUE)
    holding <- .c_vec(holding_cost, n, TRUE)
    initial <- .p_day(initial_stock)
    terminal <- .p_day(terminal_stock)
    if (!is.null(budget)) {
      inp$demand <- list(item=gross)
      inp$capacity <- as.list(cap)
      out <- .c_solve_lots(inp,budget)
      if (!is.null(out$production)) {
        out$production <- out$production$item
        out$ending_inventory <- out$ending_inventory$item
        out$capacity_used <- NULL
      }
      return(out)
    }
    upper <- sum(gross) + terminal
    if (initial > upper) return(list(status = "INFEASIBLE", code = "ERR_NO_FEASIBLE_LOT_PLAN"))
    states <- list(list(stock = initial, cost = 0, units = numeric(), ending = numeric()))
    for (t in seq_len(n)) {
      upper <- upper - gross[t]
      nextstates <- list()
      for (s in states) {
        lo <- max(0, gross[t] - s$stock)
        hi <- min(cap[t], upper + gross[t] - s$stock)
        if (lo > hi) next
        for (u in seq.int(lo, hi)) {
          end <- s$stock + u - gross[t]
          key <- as.character(end)
          if (t == n && end != terminal) next
          cost <- .p_limit(s$cost + fixed[t] * (u > 0) + u * variable[t] + end * holding[t])
          prev <- nextstates[[key]]
          candidate <- c(s$units, u)
          tie <- !is.null(prev) && cost == prev$cost
          if (is.null(prev) || cost < prev$cost || (tie && .p_score_wins(-candidate, -prev$units))) {
            nextstates[[key]] <- list(stock = end, cost = cost, units = candidate, ending = c(s$ending, end))
          }
        }
      }
      states <- nextstates
    }
    best <- states[[as.character(terminal)]]
    if (is.null(best)) return(list(status = "INFEASIBLE", code = "ERR_NO_FEASIBLE_LOT_PLAN"))
    out <- list(production=as.list(best$units),ending_inventory=as.list(best$ending),total_cost=.p_txt(best$cost))
    if (bound_details) {
      total <- sum(gross)+terminal-initial
      out$activation_bounds <- list(item=lapply(seq_along(cap),function(t)
        list(period=t-1L,lot_limit=min(cap[t],total),unit_limit=min(cap[t],total),capacity_units=cap[t],horizon_units=total,lot_multiple=1)))
    }
    out
  })
}

planning_drp <- function(demand, opening, lanes, scheduled_receipts = NULL,stock_lots=NULL,
                         sourcing=NULL, fixed_shipments=NULL) {
  inp <- as.list(environment())
  .p_seed("planning.drp", inp, function() {
    .p_check(is.null(sourcing) || identical(sourcing,"network"))
    constrained <- any(vapply(lanes,function(r) length(r$capacity)>1L || is.list(r$capacity) ||
                    any(c("dispatch_lot","received_lot","eligible","unit_cost","fixed_cost") %in% names(r)),FALSE))
    .p_check(is.null(fixed_shipments) || is.list(fixed_shipments),"ERR_DRP_FIXED_SHIPMENT")
    if(length(fixed_shipments)>0L || identical(sourcing,"network") || constrained ||
       anyDuplicated(vapply(lanes,function(r) .p_id(r$destination),""))>0L)
      return(.drp_network(demand,opening,lanes,scheduled_receipts,stock_lots,fixed_shipments))
    nodes <- .p_sort(names(demand))
    .p_check(length(nodes) && setequal(nodes, names(opening)) &&
               all(names(scheduled_receipts) %in% nodes))
    n <- length(demand[[1L]])
    external <- .p_map(demand, function(x) .c_vec(x, n))
    arrivals <- lapply(external, function(x) numeric(n))
    for (node in names(scheduled_receipts)) arrivals[[node]] <- .c_vec(scheduled_receipts[[node]], n)
    stock <- .p_map(opening, .p_dec)
    links <- .p_named(lanes)
    links <- links[.p_sort(names(links))]
    incoming <- stats::setNames(vector("list", length(nodes)), nodes)
    parents <- outgoing <- incoming
    for (id in names(links)) {
      link <- links[[id]]
      .p_check(link$source %in% nodes && link$destination %in% nodes &&
                 !length(incoming[[link$destination]]))
      incoming[[link$destination]] <- id
      parents[[link$destination]] <- link$source
      outgoing[[link$source]] <- c(outgoing[[link$source]], id)
      links[[id]]$lead_time <- .p_day(link$lead_time)
      links[[id]]$capacity <- .p_dec(link$capacity)
    }
    order <- .p_topology(parents, "ERR_NETWORK_CYCLE")
    tagged <- if(is.null(stock_lots)) list() else .p_named(stock_lots)
    balances <- stats::setNames(list(),character())
    eligible <- list()
    for (lot in .p_sort(names(tagged))) {
      row <- tagged[[lot]]
      node <- .p_id(row$node)
      .p_check(node %in% nodes && (identical(row$local_use,TRUE)||identical(row$local_use,FALSE)) &&
               "transfer_lanes" %in% names(row),"ERR_DRP_RIGHTS")
      routes <- vapply(row$transfer_lanes,.p_id,"",USE.NAMES=FALSE)
      .p_check(!anyDuplicated(routes) && all(routes %in% outgoing[[node]]),"ERR_DRP_RIGHTS")
      qty <- .p_dec(row$qty)
      balances[[lot]] <- qty
      stock[[node]] <- stock[[node]]-qty
      .p_check(stock[[node]]>=0,"ERR_DRP_STOCK")
      eligible[[node]][[lot]] <- list(local=row$local_use,routes=routes,degree=length(routes)+as.integer(row$local_use))
    }
    eligible <- lapply(eligible,function(rows) rows[order(vapply(rows,"[[",0,"degree"),names(rows),method="radix")])
    simulated <- balances
    draws <- list()
    take_lots <- function(node,lane,req,plan,t) {
      left <- req
      for (lot in names(eligible[[node]])) {
        r <- eligible[[node]][[lot]]
        if (!(if(is.null(lane)) r$local else lane %in% r$routes)) next
        use <- min(left,if(plan) simulated[[lot]] else balances[[lot]])
        if(use>0) {
          left <- left-use
          if(plan) simulated[[lot]] <<- simulated[[lot]]-use else {
            balances[[lot]] <<- balances[[lot]]-use
            draws[[length(draws)+1L]] <<- list(lot_id=lot,node=node,day=t-1L,lane_id=lane,qty=.p_txt(use))
          }
        }
        if(!left) break
      }
      req-left
    }
    gross <- external
    booked <- lapply(links, function(lane) numeric(n))
    for (dst in rev(order)) {
      id <- incoming[[dst]]
      if (!length(id)) next
      lane <- links[[id]]
      balance <- stock[[dst]]
      for (t in seq_len(n)) {
        required <- gross[[dst]][t]
        if (!is.null(stock_lots)) {
          local <- external[[dst]][t]
          required <- local-take_lots(dst,NULL,local,TRUE,t)
          for(route in outgoing[[dst]]) {
            req <- booked[[route]][t]
            required <- .p_limit(required+req-take_lots(dst,route,req,TRUE,t))
          }
        }
        balance <- .p_limit(balance + arrivals[[dst]][t] - required)
        latest <- t - lane$lead_time
        if (balance < 0 && latest >= 1L) {
          for (d in seq.int(latest, 1L)) {
            requested <- min(-balance, lane$capacity - booked[[id]][d])
            booked[[id]][d] <- booked[[id]][d] + requested
            gross[[lane$source]][d] <- .p_limit(gross[[lane$source]][d] + requested)
            balance <- balance + requested
            if (balance == 0) break
          }
        }
        balance <- max(0, balance)
      }
    }
    ending <- unmet <- lapply(external, function(x) numeric(n))
    moves <- list()
    for (t in seq_len(n)) {
      daily <- list()
      for (src in order) {
        stock[[src]] <- .p_limit(stock[[src]] + arrivals[[src]][t])
        tagged <- take_lots(src,NULL,external[[src]][t],FALSE,t)
        served <- min(stock[[src]], external[[src]][t]-tagged)
        unmet[[src]][t] <- external[[src]][t] - served-tagged
        stock[[src]] <- stock[[src]] - served
        for (id in outgoing[[src]]) {
          req <- booked[[id]][t]
          if (req == 0) next
          tagged <- take_lots(src,id,req,FALSE,t)
          free <- min(stock[[src]],req-tagged)
          sent <- free+tagged
          lane <- links[[id]]
          d <- t + lane$lead_time
          arrivals[[lane$destination]][d] <- .p_limit(arrivals[[lane$destination]][d] + sent)
          stock[[src]] <- stock[[src]] - free
          daily[[id]] <- list(lane_id = id, ship_day = t - 1L, arrival_day = d - 1L,
                              planned_qty = .p_txt(req), qty = .p_txt(sent))
        }
        ending[[src]][t] <- .p_limit(stock[[src]]+sum(unlist(balances[names(eligible[[src]])])))
      }
      moves <- c(moves, unname(daily[.p_sort(names(daily))]))
    }
    out <- list(shipments = moves, ending_inventory = lapply(ending, .c_texts), unmet = lapply(unmet, .c_texts))
    if (!is.null(stock_lots)) {
      if(length(draws)) draws <- draws[order(vapply(draws,"[[",0,"day"),vapply(draws,"[[","","node"),
        vapply(draws,function(r) if(is.null(r$lane_id)) "" else r$lane_id,""),vapply(draws,"[[","","lot_id"),method="radix")]
      out$stock_draws <- draws
      out$remaining_stock_lots <- lapply(balances,.p_txt)
    }
    out
  })
}
